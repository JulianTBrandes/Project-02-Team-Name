library(tidyverse)
library(broom)
library(scales)

english_education <- readr::read_csv("data/english_education.csv",
                                     show_col_types = FALSE)

dir.create("figures", showWarnings = FALSE)

#Prepare towns

towns <- english_education %>%
  filter(income_flag %in% c("Lower deprivation towns",
                            "Mid deprivation towns",
                            "Higher deprivation towns"),
         !is.na(highest_level_qualification_achieved_b_age_22_average_score)) %>%
  mutate(
    income_flag = factor(income_flag,
                         levels = c("Lower deprivation towns",
                                    "Mid deprivation towns",
                                    "Higher deprivation towns")),
    size_flag = factor(size_flag,
                       levels = c("Small Towns", "Medium Towns", "Large Towns")),
    score22 = highest_level_qualification_achieved_b_age_22_average_score
  )

cat("Towns analysed:", nrow(towns), "\n")

# Model age-22 score ~ income group

fit <- lm(score22 ~ income_flag, data = towns)
print(summary(fit))
cat(sprintf("\nIncome group explains %.1f%% of the variation in age-22 scores;\n%.1f%% is left over within income groups.\n",
            100 * glance(fit)$r.squared, 100 * (1 - glance(fit)$r.squared)))

resid_sd <- sd(residuals(fit))

towns <- towns %>%
  mutate(
    predicted = fitted(fit),
    residual  = residuals(fit),
    performance = case_when(
      residual >  resid_sd ~ "Overperformer",
      residual < -resid_sd ~ "Underperformer",
      TRUE                 ~ "Typical"
    ),
    performance = factor(performance,
                         levels = c("Underperformer", "Typical", "Overperformer"))
  )

perf_cols <- c(Underperformer = "#C0392B", Typical = "grey70", Overperformer = "#2471A3")


# How much outcomes vary within income groups

spread_table <- towns %>%
  group_by(income_flag) %>%
  summarise(
    n_towns  = n(),
    mean     = mean(score22),
    sd       = sd(score22),
    iqr      = IQR(score22),
    min      = min(score22),
    max      = max(score22),
    range    = max - min,
    n_over   = sum(performance == "Overperformer"),
    n_under  = sum(performance == "Underperformer"),
    .groups = "drop"
  )
print(spread_table, width = Inf)

# Overlap: share of higher-deprivation towns scoring above the
# lower-deprivation median
lower_median <- median(towns$score22[towns$income_flag == "Lower deprivation towns"])
overlap <- mean(towns$score22[towns$income_flag == "Higher deprivation towns"] > lower_median)
cat(sprintf("\n%.1f%% of higher-deprivation towns score above the lower-deprivation median.\n",
            100 * overlap))

# Figure 1: spread of outcomes within each income group
p1 <- ggplot(towns, aes(x = income_flag, y = score22)) +
  geom_boxplot(outlier.shape = NA, fill = NA, colour = "grey40", width = 0.5) +
  geom_jitter(aes(colour = performance), width = 0.18, alpha = 0.7, size = 1.4) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3,
               fill = "white", colour = "black") +
  scale_colour_manual(values = perf_cols, name = NULL) +
  labs(
    title = "Educational outcomes vary widely among towns with similar income levels",
    subtitle = sprintf(
      "Each point is a town. Colour = residual from score ~ income group (+/-1 SD = %.2f). Diamond = group mean.",
      resid_sd),
    x = NULL,
    y = "Average qualification score at age 22"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.major.x = element_blank())
p1

# Figure 2: residual distribution (who over/under-performs)
p2 <- ggplot(towns, aes(x = residual, fill = performance)) +
  geom_histogram(binwidth = 0.05, colour = "white", boundary = 0) +
  geom_vline(xintercept = c(-resid_sd, resid_sd), linetype = "dashed") +
  facet_wrap(~income_flag, ncol = 1) +
  scale_fill_manual(values = perf_cols, name = NULL) +
  labs(
    title = "Residuals: how far each town is from what its income group predicts",
    subtitle = "Dashed lines mark +/-1 standard deviation of the residuals",
    x = "Residual (actual minus predicted age-22 score)", y = "Number of towns"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")
p2

# Which characteristics distinguish over and underperformers
char_long <- towns %>%
  transmute(
    performance,
    `Town size`            = as.character(size_flag),
    `Coastal status`       = coastal_detailed,
    `Travel-to-work area`  = ttwa_classification,
    `Region`               = rgn11nm
  ) %>%
  pivot_longer(-performance, names_to = "characteristic", values_to = "category") %>%
  filter(!is.na(category))

# Share of each performance group falling in each category
char_share <- char_long %>%
  count(characteristic, performance, category) %>%
  group_by(characteristic, performance) %>%
  mutate(share = n / sum(n)) %>%
  ungroup() %>%
  complete(nesting(characteristic, category), performance,
           fill = list(n = 0, share = 0))

# Compare each group's share with the share among ALL towns
overall_share <- char_long %>%
  count(characteristic, category) %>%
  group_by(characteristic) %>%
  mutate(overall = n / sum(n)) %>%
  ungroup() %>%
  select(-n)

char_share <- char_share %>%
  left_join(overall_share, by = c("characteristic", "category")) %>%
  mutate(diff_pp = 100 * (share - overall),
         characteristic = factor(characteristic,
                                 levels = c("Town size", "Coastal status",
                                            "Travel-to-work area", "Region")))


# Figure 3: heatmap. Fill = percentage-point difference from all towns;
# label = % of the performance group in that category.
p3 <- ggplot(rates_plot, aes(x = x, y = label, fill = outcome)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, colour = "grey30") +
  geom_vline(xintercept = c(-overall_under, overall_over),
             linetype = "dashed", colour = "grey40") +
  geom_text(aes(label = percent(rate, accuracy = 1),
                hjust = ifelse(outcome == "Underperform", 1.15, -0.15)),
            size = 3.2) +
  facet_grid(characteristic ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_x_continuous(labels = \(v) percent(abs(v), accuracy = 1),
                     limits = c(-0.42, 0.42), breaks = seq(-0.4, 0.4, 0.1)) +
  scale_fill_manual(values = c(Underperform = "#C0392B", Overperform = "#2471A3"),
                    labels = c("% that underperform", "% that overperform"),
                    name = NULL) +
  labs(
    title = "Which kinds of towns are most likely to beat, or fall short of, their income level?",
    subtitle = paste0(
      "For each type of town: the share that score well below (left) or well above (right) what their income level predicts.\n",
      "Dashed lines = the average across all towns (about 15% each way). Number of towns in brackets."),
    x = NULL, y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top",
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        plot.title.position = "plot")
p3
    

# Chi-squared tests: is each characteristic associated with performance group?
chi_results <- char_long %>%
  group_by(characteristic) %>%
  summarise(
    test = list(suppressWarnings(chisq.test(table(category, performance),
                                            simulate.p.value = TRUE, B = 5000))),
    .groups = "drop"
  ) %>%
  mutate(statistic = map_dbl(test, "statistic"),
         p_value   = map_dbl(test, "p.value"),
         cramers_v = map2_dbl(test, characteristic, \(t, ch) {
           tab <- t$observed
           sqrt(t$statistic / (sum(tab) * (min(dim(tab)) - 1)))
         })) %>%
  select(-test) %>%
  arrange(desc(cramers_v))
cat("\nAssociation between each characteristic and performance group:\n")
print(chi_results)

# Residuals as a continuous outcome, all characteristics together
fit_chars <- lm(residual ~ size_flag + coastal_detailed + ttwa_classification + rgn11nm,
                data = towns)
cat("\nResidual ~ geographic characteristics:\n")
print(anova(fit_chars))
cat(sprintf("Geographic characteristics explain %.1f%% of the residual variation.\n",
            100 * glance(fit_chars)$r.squared))

# What are young people doing at 22 (and 19)?
# Highest qualification by age 22 (the dataset's age-22 measures)
qual22 <- towns %>%
  select(performance,
         `Below level 1`   = highest_level_qualification_achieved_by_age_22_less_than_level_1,
         `Level 1-2`       = highest_level_qualification_achieved_by_age_22_level_1_to_level_2,
         `Level 3-5`       = highest_level_qualification_achieved_by_age_22_level_3_to_level_5,
         `Level 6+ (degree)` = highest_level_qualification_achieved_by_age_22_level_6_or_above) %>%
  pivot_longer(-performance, names_to = "qualification", values_to = "pct") %>%
  group_by(performance, qualification) %>%
  summarise(mean_pct = mean(pct, na.rm = TRUE), .groups = "drop") %>%
  # small cells are suppressed (NA) in some towns, so the four averages do not
  # sum to exactly 100; rescale so each bar is a full distribution
  group_by(performance) %>%
  mutate(mean_pct = 100 * mean_pct / sum(mean_pct)) %>%
  ungroup() %>%
  mutate(qualification = factor(qualification,
                                levels = c("Below level 1", "Level 1-2",
                                           "Level 3-5", "Level 6+ (degree)")))
print(qual22 %>% pivot_wider(names_from = qualification, values_from = mean_pct))

p4 <- ggplot(qual22, aes(x = performance, y = mean_pct, fill = qualification)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.0f%%", mean_pct)),
            position = position_stack(vjust = 0.5), size = 3.5) +
  scale_fill_brewer(palette = "Blues", name = "Highest qualification\nby age 22") +
  labs(
    title = "Highest qualification reached by age 22, by performance group",
    subtitle = "Average across towns in each group, rescaled to 100% (some small cells are suppressed in the source data)",
    x = NULL, y = "% of cohort"
  ) +
  theme_minimal(base_size = 12)
p4

# Activity at age 19 
act19 <- towns %>%
  select(performance,
         `Higher education`      = activity_at_age_19_full_time_higher_education,
         `Further education`     = activity_at_age_19_sustained_further_education,
         `Apprenticeship`        = activity_at_age_19_appprenticeships,
         `Employed (earning 10k+)`      = activity_at_age_19_employment_with_earnings_above_10_000,
         `Out of work`           = activity_at_age_19_out_of_work) %>%
  pivot_longer(-performance, names_to = "activity", values_to = "pct") %>%
  group_by(performance, activity) %>%
  summarise(mean_pct = mean(pct, na.rm = TRUE), .groups = "drop") %>%
  mutate(activity = fct_reorder(activity, mean_pct))

p5 <- ggplot(act19, aes(x = mean_pct, y = activity, fill = performance)) +
  geom_col(position = position_dodge2(width = 0.75, reverse = TRUE), width = 0.7) +
  scale_fill_manual(values = perf_cols, name = NULL) +
  labs(
    title = "What young people were doing at age 19, by performance group",
    subtitle = "Average % of cohort across towns (categories are not mutually exclusive)",
    x = "% of cohort", y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

# Top and bottom towns within each income group 
extremes <- towns %>%
  group_by(income_flag) %>%
  arrange(desc(residual), .by_group = TRUE) %>%
  slice(c(1:5, (n() - 4):n())) %>%
  ungroup() %>%
  select(income_flag, town11nm, rgn11nm, size_flag, coastal_detailed,
         score22, predicted, residual, performance)
print(extremes, n = Inf, width = Inf)

baseline_col <- "All towns\n(baseline)"
heat_data <- bind_rows(
  overall_share %>%
    mutate(performance = baseline_col, share = overall, diff_pp = NA_real_),
  char_share %>% mutate(performance = as.character(performance))
) %>%
  mutate(
    performance = factor(performance,
                         levels = c(baseline_col, "Underperformer", "Typical", "Overperformer")),
    characteristic = factor(characteristic,
                            levels = c("Town size", "Coastal status",
                                       "Travel-to-work area", "Region"))
  )

rate_long <- towns %>%
  transmute(
    performance,
    `Town size`           = as.character(size_flag),
    `Coastal status`      = case_when(
      str_detect(coastal_detailed, "seaside")       ~ "Seaside town",
      str_detect(coastal_detailed, "other coastal") ~ "Other coastal town",
      str_detect(coastal_detailed, "non-coastal")   ~ "Non-coastal town"),
    `Travel-to-work area` = ttwa_classification,
    `Region`              = rgn11nm
  ) %>%
  pivot_longer(-performance, names_to = "characteristic", values_to = "category") %>%
  filter(!is.na(category))

rates <- rate_long %>%
  group_by(characteristic, category) %>%
  summarise(n = n(),
            Underperform = mean(performance == "Underperformer"),
            Overperform  = mean(performance == "Overperformer"),
            .groups = "drop") %>%
  mutate(label = paste0(category, " (", n, ")"),
         characteristic = factor(characteristic,
                                 levels = c("Town size", "Coastal status",
                                            "Travel-to-work area", "Region")),
         label = fct_reorder(label, Overperform - Underperform))

overall_under <- mean(towns$performance == "Underperformer")
overall_over  <- mean(towns$performance == "Overperformer")

rates_plot <- rates %>%
  pivot_longer(c(Underperform, Overperform), names_to = "outcome", values_to = "rate") %>%
  mutate(x = ifelse(outcome == "Underperform", -rate, rate),
         outcome = factor(outcome, levels = c("Underperform", "Overperform")))



