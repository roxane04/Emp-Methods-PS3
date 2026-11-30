
# Angrist and Lavy (1999) - Table 4
# Specifications 1 and 2 only

library(haven)
library(AER)
library(sandwich)
library(lmtest)
library(dplyr)
library(tidyr)
library(ggplot2)
library(knitr)
library(kableExtra)

# 1. Load data
d <- read_dta("C:/Users/roxan/OneDrive/Documents/Master UZH/S1/Empirical Methods/Problem Sets/PS3/Converted do files/final5.dta")


# 2. Prepare data

# Correct test scores
d$avgverb[!is.na(d$avgverb) & d$avgverb > 100] <-
  d$avgverb[!is.na(d$avgverb) & d$avgverb > 100] - 100

d$avgmath[!is.na(d$avgmath) & d$avgmath > 100] <-
  d$avgmath[!is.na(d$avgmath) & d$avgmath > 100] - 100

# Exclude observations with zero test-takers
d$avgverb[!is.na(d$verbsize) & d$verbsize == 0] <- NA
d$avgmath[!is.na(d$mathsize) & d$mathsize == 0] <- NA

# Construct instrument
d$func1 <- d$c_size / (floor((d$c_size - 1) / 40) + 1)

# Apply sample restrictions
d <- subset(d,
            classize > 1 & classize < 45 &
              c_size > 5 & c_leom == 1 & c_pik < 3 &
              !is.na(avgverb))

# Construct additional controls
d$c_size2 <- d$c_size^2 / 100

d$trend <- NA_real_

i <- !is.na(d$c_size) & d$c_size >= 0 & d$c_size <= 40
d$trend[i] <- d$c_size[i]

i <- !is.na(d$c_size) & d$c_size >= 41 & d$c_size <= 80
d$trend[i] <- 20 + d$c_size[i] / 2

i <- !is.na(d$c_size) & d$c_size >= 81 & d$c_size <= 120
d$trend[i] <- 100/3 + d$c_size[i] / 3

i <- !is.na(d$c_size) & d$c_size >= 121 & d$c_size <= 160
d$trend[i] <- 130/3 + d$c_size[i] / 4


# 3. Estimation function

estimate_iv <- function(outcome, controls, data, label) {
  
  # Define endogenous variable and instruments
  rhs <- paste(c("classize", controls), collapse = " + ")
  instruments <- paste(c("func1", controls), collapse = " + ")
  
  formula <- as.formula(
    paste(outcome, "~", rhs, "|", instruments)
  )
  
  # Exclude observations with missing estimation variables
  variables <- unique(c(all.vars(formula), "schlcode"))
  sample <- data[complete.cases(data[, variables]), ]
  
  # Estimate 2SLS
  model <- ivreg(formula, data = sample)
  
  # School-clustered standard errors
  robust_se <- vcovCL(
    model,
    cluster = sample$schlcode,
    type = "HC1"
  )
  
  cat("\n", label, "\n")
  cat("Observations:", nobs(model), "\n")
  print(coeftest(model, vcov. = robust_se))
  
  return(model)
}


# 4. Full-sample regressions

specifications <- list(
  tipuach = c("tipuach"),
  tipuach_size = c("tipuach", "c_size"),
  tipuach_size2 = c("tipuach", "c_size", "c_size2")
)

for (outcome in c("avgverb", "avgmath")) {
  
  for (spec in names(specifications)) {
    
    results[[paste(outcome, spec, sep = "_")]] <-
      estimate_iv(
        outcome,
        specifications[[spec]],
        d,
        paste("Full-sample regression:", outcome, "-", spec)
      )
  }
}


# 5. Create regression table

library(knitr)

# Variables to display
variables <- c("classize", "tipuach", "c_size", "c_size2")

row_labels <- c(
  "Class size",
  "Percent of disadvantaged students",
  "Enrollment",
  "Enrollment squared / 100"
)

# Regression names in the order they should appear
model_names <- c(
  "avgverb_tipuach",
  "avgverb_tipuach_size",
  "avgverb_tipuach_size2",
  "avgmath_tipuach",
  "avgmath_tipuach_size",
  "avgmath_tipuach_size2"
)

column_names <- c(
  "(1)", "(2)", "(3)",
  "(4)", "(5)", "(6)"
)

# Extract coefficient and standard error
get_results <- function(model, variable) {
  
  if (!variable %in% names(coef(model))) {
    return("")
  }
  
  estimate <- coef(model)[variable]
  
  se <- sqrt(diag(vcovCL(
    model,
    cluster = model$model$schlcode,
    type = "HC1"
  )))[variable]
  
  p_value <- 2 * pnorm(abs(estimate / se), lower.tail = FALSE)
  
  stars <- if (p_value < 0.01) "***"
  else if (p_value < 0.05) "**"
  else if (p_value < 0.10) "*"
  else ""
  
  paste0(
    sprintf("%.3f", estimate), stars,
    "<br>(",
    sprintf("%.3f", se), ")"
  )
}

# Create empty table
reg_table <- data.frame(
  Variable = row_labels
)

# Fill the six regression columns
for (i in seq_along(model_names)) {
  
  reg_table[[column_names[i]]] <- sapply(
    variables,
    function(v) get_results(
      results[[model_names[i]]],
      v
    )
  )
}

# Display table
knitr::kable(
  reg_table,
  format = "html",
  escape = FALSE,
  align = "lcccccc",
  caption = "2SLS Estimates: Class Size and Student Achievement"
) %>%
  kableExtra::add_header_above(c(
    " " = 1,
    "Reading comprehension" = 3,
    "Math" = 3
  ))


#6. Figure 1: Predicted and actual class size

library(ggplot2)
library(dplyr)
library(tidyr)

# Calculate average actual and predicted class size by cohort enrolment
plot_data <- d %>%
  filter(!is.na(c_size), !is.na(classize), !is.na(func1)) %>%
  group_by(c_size) %>%
  summarise(
    Actual = mean(classize),
    Predicted = mean(func1),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(Actual, Predicted),
    names_to = "Type",
    values_to = "Class_size"
  )

# Create figure
figure <- ggplot(plot_data,
                 aes(x = c_size, y = Class_size, color = Type)) +
  geom_line(aes(linetype = Type), linewidth = 0.9) +
  geom_point(size = 1.5) +
  geom_vline(
    xintercept = c(40, 80, 120),
    linetype = "dashed",
    color = "grey50"
  ) +
  scale_color_manual(
    values = c("Actual" = "black", "Predicted" = "red")
  ) +
  labs(
    title = "Actual Class Size and Maimonides' Rule Prediction",
    x = "Cohort enrolment",
    y = "Average class size",
    color = "",
    linetype = ""
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(figure)

# Save figure
ggsave("Class_Size_Maimonides_Rule.png",
       figure, width = 9, height = 5, dpi = 300)


# 7. Local fuzzy RD analysis

library(ggplot2)
library(dplyr)
library(tidyr)
library(sandwich)
library(lmtest)

# Keep observations within five students of an enrolment threshold
rd_data <- d %>%
  mutate(
    cutoff = case_when(
      c_size >= 35 & c_size <= 45 ~ 40,
      c_size >= 75 & c_size <= 85 ~ 80,
      c_size >= 115 & c_size <= 125 ~ 120,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(cutoff)) %>%
  mutate(
    distance = c_size - cutoff,
    above = as.integer(distance > 0)
  )

# Estimate the first stage and reduced forms
# The model includes threshold fixed effects and local linear trends.

rd_first_stage <- lm(
  classize ~ above + distance + above:distance +
    factor(cutoff) + tipuach,
  data = rd_data
)

rd_reading <- lm(
  avgverb ~ above + distance + above:distance +
    factor(cutoff) + tipuach,
  data = rd_data
)

rd_math <- lm(
  avgmath ~ above + distance + above:distance +
    factor(cutoff) + tipuach,
  data = rd_data
)

# School-clustered standard errors
rd_results <- list(
  "First stage: Class size" = rd_first_stage,
  "Reduced form: Reading" = rd_reading,
  "Reduced form: Math" = rd_math
)

for (name in names(rd_results)) {
  cat("\n", name, "\n")
  model <- rd_results[[name]]
  
  # Use the observations actually included in each regression
  model_data <- model.frame(model)
  
  # Match the school identifiers to the estimation sample
  school_ids <- rd_data$schlcode[
    as.integer(rownames(model_data))
  ]
  
  print(coeftest(
    model,
    vcov. = vcovCL(model, cluster = school_ids, type = "HC1")
  ))
}

# Fuzzy RD: instrument actual class size with being above the threshold
rd_iv_reading <- ivreg(
  avgverb ~ classize + distance + above:distance +
    factor(cutoff) + tipuach |
    above + distance + above:distance +
    factor(cutoff) + tipuach,
  data = rd_data
)

rd_iv_math <- ivreg(
  avgmath ~ classize + distance + above:distance +
    factor(cutoff) + tipuach |
    above + distance + above:distance +
    factor(cutoff) + tipuach,
  data = rd_data
)

# Report fuzzy RD estimates with school-clustered standard errors
cat("\nFuzzy RD: Reading\n")
print(coeftest(
  rd_iv_reading,
  vcov. = vcovCL(
    rd_iv_reading,
    cluster = rd_data$schlcode[as.integer(rownames(model.frame(rd_iv_reading)))],
    type = "HC1"
  )
))

cat("\nFuzzy RD: Math\n")
print(coeftest(
  rd_iv_math,
  vcov. = vcovCL(
    rd_iv_math,
    cluster = rd_data$schlcode[as.integer(rownames(model.frame(rd_iv_math)))],
    type = "HC1"
  )
))


# 8. Figure 3: class size and achievement around the thresholds

plot_data <- rd_data %>%
  select(distance, classize, avgverb, avgmath) %>%
  pivot_longer(
    cols = c(classize, avgverb, avgmath),
    names_to = "outcome",
    values_to = "value"
  ) %>%
  filter(!is.na(value)) %>%
  mutate(
    outcome = factor(
      outcome,
      levels = c("classize", "avgverb", "avgmath"),
      labels = c("Actual class size", "Reading score", "Math score")
    ),
    side = ifelse(distance <= 0, "At/below threshold", "Above threshold")
  )

# Calculate average outcome at each enrolment distance
plot_means <- plot_data %>%
  group_by(outcome, distance) %>%
  summarise(
    mean_value = mean(value),
    .groups = "drop"
  )

figure <- ggplot() +
  geom_smooth(
    data = plot_data,
    aes(x = distance, y = value, color = side),
    method = "lm",
    formula = y ~ x,
    se = FALSE
  ) +
  geom_point(
    data = plot_means,
    aes(x = distance, y = mean_value),
    size = 2.5
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed"
  ) +
  facet_wrap(~outcome, scales = "free_y", nrow = 1) +
  scale_x_continuous(breaks = -5:5) +
  labs(
    title = "Discontinuities Around Maimonides' Rule Thresholds",
    subtitle = "Local sample: five students on either side of each threshold",
    x = "Distance from enrolment threshold",
    y = "Average value",
    color = "Enrolment"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

print(figure)

ggsave(
  "RD_Extension_Figure.png",
  figure,
  width = 12,
  height = 5,
  dpi = 300
)
9. Figure 4: Robustness checks of RD estimates
# Prepare data
d$avgverb[!is.na(d$avgverb) & d$avgverb > 100] <- d$avgverb[!is.na(d$avgverb) & d$avgverb > 100] - 100
d$avgmath[!is.na(d$avgmath) & d$avgmath > 100] <- d$avgmath[!is.na(d$avgmath) & d$avgmath > 100] - 100
d$avgverb[!is.na(d$verbsize) & d$verbsize == 0] <- NA
d$avgmath[!is.na(d$mathsize) & d$mathsize == 0] <- NA

d <- subset(d, classize > 1 & classize < 45 &
              c_size > 5 & c_leom == 1 & c_pik < 3 &
              !is.na(avgverb))

# One row of the table
one_row <- function(label, bw = 5, donut = 0, order = 1,
                    cutoffs = c(40, 80, 120), placebo = FALSE) {
  
  rd <- bind_rows(lapply(cutoffs, function(c0) {
    d %>%
      mutate(cutoff = c0, distance = c_size - c0) %>%
      filter(abs(distance) <= bw)
  }))
  rd$above <- as.integer(rd$distance > 0)
  if (donut > 0) rd <- rd[abs(rd$distance) > donut, ]
  
  controls <- "tipuach + distance + above:distance"
  if (order == 2) controls <- paste(controls, "+ I(distance^2) + above:I(distance^2)")
  if (length(cutoffs) > 1) controls <- paste(controls, "+ factor(cutoff)")
  
  est <- function(outcome, type) {
    r <- rd[complete.cases(rd[, c(outcome, "classize", "tipuach", "schlcode")]), ]
    if (type == "first") {
      m <- lm(as.formula(paste("classize ~ above +", controls)), data = r)
      term <- "above"
    } else {
      m <- ivreg(as.formula(paste(outcome, "~ classize +", controls,
                                  "| above +", controls)), data = r)
      term <- "classize"
    }
    ct <- coeftest(m, vcov. = vcovCL(m, cluster = r$schlcode, type = "HC1"))
    b <- ct[term, 1]; se <- ct[term, 2]; p <- ct[term, 4]
    stars <- ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))
    sprintf("%.3f%s (%.3f)", b, stars, se)
  }
  
  n_read <- sum(complete.cases(rd[, c("avgverb", "classize", "tipuach", "schlcode")]))
  
  data.frame(
    Specification = label,
    FirstStage    = est("avgverb", "first"),
    ReadingFuzzy  = if (placebo) "not meaningful" else est("avgverb", "fuzzy"),
    MathFuzzy     = if (placebo) "not meaningful" else est("avgmath", "fuzzy"),
    N             = n_read
  )
}

# A failing row needs to show NA instead of stopping the script
safe_row <- function(...) {
  tryCatch(one_row(...), error = function(e) {
    data.frame(Specification = list(...)[[1]], FirstStage = NA,
               ReadingFuzzy = NA, MathFuzzy = NA, N = NA)
  })
}

# The table
robust_table <- bind_rows(
  safe_row("Baseline, +/-5, linear"),
  safe_row("Bandwidth +/-3",        bw = 3),
  safe_row("Bandwidth +/-7",        bw = 7),
  safe_row("Bandwidth +/-10",       bw = 10),
  safe_row("Quadratic, +/-5",       bw = 5,  order = 2),
  safe_row("Quadratic, +/-10",      bw = 10, order = 2),
  safe_row("Donut, drop within 1",  donut = 1),
  safe_row("Donut, drop within 2",  donut = 2),
  safe_row("Cutoff 40 only",        cutoffs = 40),
  safe_row("Cutoff 80 only",        cutoffs = 80),
  safe_row("Cutoff 120 only",       cutoffs = 120),
  safe_row("Placebo cutoffs (30, 50, 65, 100)",
           cutoffs = c(30, 50, 65, 100), placebo = TRUE)
)

# Print and save
print(kable(robust_table, format = "pipe", align = "lcccr"))
