# Applied Econometrics | H-1B and non-H-1B employment and wages, 2015–2024
# Open FinalProject.Rproj and run sections from the top.

# 01. Project setup ----
if (!file.exists("final_dataset.csv")) {
  stop("Open FinalProject.Rproj and run from the project root.")
}
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# 02. Import data ----
final_dataset <- read.csv("final_dataset.csv", stringsAsFactors = FALSE)
print(dim(final_dataset))
# View(final_dataset)  # Optional in RStudio

# 03. Check the state-occupation-year panel ----
panel <- subset(final_dataset, select = -wage_fill_source)
keys <- c("EMPLOYER_STATE", "PREFIX", "Year")
stopifnot(!anyNA(panel[keys]))
counts <- with(panel, table(EMPLOYER_STATE, PREFIX, Year))
print(dim(counts))  # States (including DC), occupations, years
print(table(observations_per_cell_year = as.vector(counts)))
stopifnot(setequal(panel$Year, 2015:2024),
          setequal(panel$EMPLOYER_STATE, c(state.abb, "DC")),
          setequal(panel$PREFIX, c(11, 15, 17, 19, 25, 29, 41)),
          all(counts == 1))

# 04. Check inputs before taking logs ----
variables <- c("total_h1b_worker", "non_h1b_total_employee", "non_h1b_average_wage")
check_values <- function(x) {
  c(missing = sum(is.na(x)), zero = sum(x == 0, na.rm = TRUE),
    negative = sum(x < 0, na.rm = TRUE))
}
print(t(sapply(panel[variables], check_values)))

# 05. Define estimation samples and log variables ----
stopifnot(all(is.finite(panel$total_h1b_worker)), all(panel$total_h1b_worker >= 0),
          all(is.finite(panel$non_h1b_total_employee)), all(panel$non_h1b_total_employee > 0),
          all(is.finite(panel$non_h1b_average_wage)), all(panel$non_h1b_average_wage > 0))

# Check whether zero counts are concentrated in particular occupations.
print(with(panel, table(PREFIX, zero_h1b = total_h1b_worker == 0)))

# Keep all rows for descriptive statistics and a log(1 + H) sensitivity check.
panel$ln_emp <- log(panel$non_h1b_total_employee)
panel$ln_wage <- log(panel$non_h1b_average_wage)
panel$ln_h1b_plus1 <- log1p(panel$total_h1b_worker)

# Main log-log sample: positive H-1B counts only.
main_sample <- subset(panel, total_h1b_worker > 0)
main_sample$ln_h1b <- log(main_sample$total_h1b_worker)
print(c(full_sample = nrow(panel), main_sample = nrow(main_sample),
        excluded_zeros = nrow(panel) - nrow(main_sample)))

# 06. Descriptive statistics and trends ----
# Summarize the seven occupations in this panel separately from national totals.
describe_sample <- function(data, sample_name) {
  stats <- function(x) {
    c(N = length(x), Mean = mean(x), SD = sd(x), Min = min(x),
      Median = median(x), Max = max(x))
  }
  data.frame(Sample = sample_name,
             Variable = c("H-1B employment", "Non-H-1B employment", "Non-H-1B average wage ($)"),
             t(sapply(data[variables], stats)), row.names = NULL)
}
table2 <- rbind(describe_sample(panel, "Full"),
                describe_sample(main_sample, "Main"))
print(table2, row.names = FALSE, digits = 8)
write.csv(table2, "output/tables/summary_table_2.csv", row.names = FALSE)

# Export a slide-ready version. Round only for display.
draw_table2 <- function(tbl) {
  png("output/tables/summary_table_2.png", width = 2400, height = 1260, res = 180)
  on.exit(dev.off())
  par(mar = rep(0, 4), family = "serif", xaxs = "i", yaxs = "i")
  plot.new()
  plot.window(c(0, 1), c(0, 1))
  text(.045, .918, "Summary Table 2.  Employment and wages by sample, 2015–2024",
       adj = 0, font = 2, cex = 1.47)
  segments(.045, c(.85, .75, .17), .955, c(.85, .75, .17), lwd = c(2, 1, 2))
  x <- c(.407, .52, .63, .72, .83, .953)
  text(.05, .80, "Variable", adj = 0, font = 2)
  text(x, .80, names(tbl)[3:8], adj = 1, font = 2)
  text(.05, c(.705, .425), c("A.  Full panel", "B.  Main regression sample (positive H-1B employment)"),
       adj = 0, font = 2)
  y <- c(.636, .57, .504, .356, .29, .224)
  text(.05, y, tbl$Variable, adj = 0)
  for (i in seq_along(y)) {
    values <- as.numeric(tbl[i, 3:8])
    labels <- mapply(function(v, d) formatC(v, format = "f", digits = d, big.mark = ","),
                     values, c(0, 1, 1, 0, 1, 0))
    text(x, y[i], labels, adj = 1)
  }
  text(.045, .112, "Notes. Each state–occupation–year observation receives equal weight. The panel covers seven occupational groups.",
       adj = 0, font = 3, cex = .88)
  text(.045, .06, "Non-H-1B outcomes are estimates. Panel B excludes 66 observations with zero H-1B employment, including 64 in sales.",
       adj = 0, font = 3, cex = .88)
}
draw_table2(table2)

# 06B. Occupational descriptive statistics ----
source("scripts/occupation_descriptives.R", encoding = "UTF-8")

# 07. Baseline pooled OLS ----
# Outcomes: log non-H-1B employment and log non-H-1B average wage.
# Explanatory variable: log H-1B employment. Cluster SEs by state.
# If needed, run once: install.packages("sandwich")
ols_emp <- lm(ln_emp ~ ln_h1b, data = main_sample, na.action = na.fail)
ols_wage <- lm(ln_wage ~ ln_h1b, data = main_sample, na.action = na.fail)

# Report the H-1B elasticity with state-clustered inference.
pooled_result <- function(model, outcome, state = main_sample$EMPLOYER_STATE,
                          term = "ln_h1b") {
  stopifnot(length(state) == nobs(model))
  G <- length(unique(state))
  V <- sandwich::vcovCL(model, cluster = state, type = "HC1", cadjust = TRUE)
  beta <- unname(coef(model)[term])
  se <- sqrt(V[term, term])
  margin <- qt(0.975, df = G - 1) * se
  data.frame(Outcome = outcome, Estimate = beta, Cluster_SE = se,
             CI_low = beta - margin, CI_high = beta + margin,
             p_value = 2 * pt(-abs(beta / se), df = G - 1),
             N = nobs(model), Clusters = G, R2 = summary(model)$r.squared)
}
ols_results <- rbind(pooled_result(ols_emp, "Non-H-1B employment"),
                     pooled_result(ols_wage, "Non-H-1B average wage"))
print(ols_results, row.names = FALSE, digits = 5)
write.csv(ols_results, "output/tables/pooled_ols.csv", row.names = FALSE)

# 08. Fixed effects regressions ----
# A: State x occupation FE + year FE
# B: State x occupation FE + state x year FE
# C: State x occupation FE + state x year FE + occupation x year FE
# Treat all three identifiers as categories. In R, s*o includes s, o and s:o.
fe_data <- transform(main_sample, s = factor(EMPLOYER_STATE),
                     o = factor(PREFIX), t_year = factor(Year))

fit_fe <- function(y) {
  # Each formula adds a set of fixed effects to the preceding model.
  list(
    A = lm(y ~ ln_h1b + s*o + t_year, data = fe_data, na.action = na.fail),
    B = lm(y ~ ln_h1b + s*o + s*t_year, data = fe_data, na.action = na.fail),
    C = lm(y ~ ln_h1b + s*o + s*t_year + o*t_year, data = fe_data, na.action = na.fail)
  )
}
fe_emp <- fit_fe(fe_data$ln_emp)
fe_wage <- fit_fe(fe_data$ln_wage)

# Reuse the same state-clustered inference as in section 07.
compare_models <- function(baseline, models, outcome) {
  fits <- c(list(OLS = baseline), models)
  rows <- lapply(fits, pooled_result, outcome = outcome)
  data.frame(Model = names(fits), do.call(rbind, rows), row.names = NULL)
}
fe_results <- rbind(compare_models(ols_emp, fe_emp, "Non-H-1B employment"),
                    compare_models(ols_wage, fe_wage, "Non-H-1B average wage"))
stopifnot(all(fe_results$N == nrow(main_sample)), all(is.finite(fe_results$Cluster_SE)))
print(fe_results[, c("Model", "Outcome", "Estimate", "Cluster_SE", "p_value")],
      row.names = FALSE, digits = 5)
write.csv(fe_results, "output/tables/ols_fe_comparison.csv", row.names = FALSE)

# 08B. Economic significance and 95% confidence intervals for Model C ----
source("scripts/economic_significance.R", encoding = "UTF-8")

# 08C. Within R-squared for the six fixed effects regressions ----
source("scripts/within_r2.R", encoding = "UTF-8")

# 09. Robustness and occupation differences ----
# 09a. Hold model C fixed. Change the transformation first, then the sample.
check_log1p <- function(data, label) {
  d <- transform(data, s = factor(EMPLOYER_STATE), o = factor(PREFIX),
                 t_year = factor(Year))
  emp <- lm(ln_emp ~ ln_h1b_plus1 + s*o + s*t_year + o*t_year,
            data = d, na.action = na.fail)
  wage <- lm(ln_wage ~ ln_h1b_plus1 + s*o + s*t_year + o*t_year,
             data = d, na.action = na.fail)
  data.frame(Specification = label, rbind(
    pooled_result(emp, "Non-H-1B employment", d$s, "ln_h1b_plus1"),
    pooled_result(wage, "Non-H-1B average wage", d$s, "ln_h1b_plus1")))
}
baseline_c <- subset(fe_results, Model == "C", select = -Model)
robust_results <- rbind(
  data.frame(Specification = "log(H), H>0", baseline_c),
  check_log1p(main_sample, "log(1+H), H>0"),
  check_log1p(panel, "log(1+H), all"))
stopifnot(all(robust_results$Clusters == 51),
          all(is.finite(robust_results$Cluster_SE)),
          all(robust_results$N == rep(c(nrow(main_sample), nrow(panel)), c(4, 2))))
print(robust_results[c("Specification", "Outcome", "N", "Estimate", "Cluster_SE", "p_value")],
      row.names = FALSE, digits = 5)
write.csv(robust_results, "output/tables/robustness_zeros.csv", row.names = FALSE)

# 09B. Sales sensitivity with model C and log(1 + H) ----
no_sales_zeros <- subset(panel, PREFIX != 41 | total_h1b_worker > 0)
no_sales <- subset(panel, PREFIX != 41)
sales_results <- rbind(
  subset(robust_results, Specification == "log(1+H), all"),
  check_log1p(no_sales_zeros, "Drop sales zeros only"),
  subset(robust_results, Specification == "log(1+H), H>0"),
  check_log1p(no_sales, "Exclude sales"),
  check_log1p(subset(no_sales, total_h1b_worker > 0), "Exclude sales, H>0"))
rownames(sales_results) <- NULL
stopifnot(all(sales_results$N == rep(c(3570, 3506, 3504, 3060, 3058), each = 2)),
          all(sales_results$Clusters == 51), all(is.finite(sales_results$Cluster_SE)))
print(sales_results[c("Specification", "Outcome", "N", "Estimate", "Cluster_SE", "p_value")],
      row.names = FALSE, digits = 5)
write.csv(sales_results, "output/tables/robustness_sales.csv", row.names = FALSE)

# 09C. Occupational heterogeneity: model C with seven slopes ----
# Requires panel from section 05. Include zero counts in both models.
occ_data <- transform(panel, s = factor(EMPLOYER_STATE), o = factor(PREFIX),
                      t_year = factor(Year))
# o:ln_h1b_plus1 without a common slope gives each occupation its own slope.
occ_emp <- lm(ln_emp ~ s*o + s*t_year + o*t_year + o:ln_h1b_plus1,
              data = occ_data, na.action = na.fail)
occ_wage <- lm(ln_wage ~ s*o + s*t_year + o*t_year + o:ln_h1b_plus1,
               data = occ_data, na.action = na.fail)

occupation_slopes <- function(fit, outcome) {
  codes <- levels(occ_data$o)
  terms <- paste0("o", codes, ":ln_h1b_plus1")
  b <- coef(fit)[terms]
  G <- nlevels(occ_data$s)
  V <- sandwich::vcovCL(fit, cluster = occ_data$s, type = "HC1",
                        cadjust = TRUE)[terms, terms]
  se <- sqrt(diag(V))
  stopifnot(length(b) == 7, all(is.finite(b)), all(se > 0), G == 51)
  margin <- qt(.975, G - 1) * se
  p <- 2 * pt(-abs(b / se), G - 1)
  slopes <- data.frame(Outcome = outcome, PREFIX = codes, Estimate = b,
                       Cluster_SE = se, CI_low = b - margin, CI_high = b + margin,
                       p_value = p, Holm_p = p.adjust(p, "holm"), row.names = NULL)
  # Joint Wald test: all seven slopes equal (six differences relative to SOC 11).
  R <- cbind(-1, diag(length(b) - 1))
  diff <- R %*% b
  F_stat <- drop(crossprod(diff, solve(R %*% V %*% t(R), diff))) / nrow(R)
  joint <- data.frame(Outcome = outcome, N = nobs(fit), Clusters = G, F_stat = F_stat,
                      df1 = nrow(R), df2 = G - 1, R2 = summary(fit)$r.squared,
                      p_value = pf(F_stat, nrow(R), G - 1, lower.tail = FALSE))
  list(slopes = slopes, joint = joint)
}
emp_test <- occupation_slopes(occ_emp, "Employment")
wage_test <- occupation_slopes(occ_wage, "Average wage")
occupation_results <- rbind(emp_test$slopes, wage_test$slopes)
joint_tests <- rbind(emp_test$joint, wage_test$joint)
print(occupation_results, row.names = FALSE, digits = 5)
print(joint_tests, row.names = FALSE, digits = 5)
write.csv(occupation_results, "output/tables/occupation_results.csv", row.names = FALSE)
write.csv(joint_tests, "output/tables/occupation_joint_tests.csv", row.names = FALSE)

# 09D. Decompose Model C variation and slope contributions by occupation ----
source("scripts/sales_decomposition.R", encoding = "UTF-8")

# 09E. Wage source sensitivity on the positive-count sample ----
source("scripts/wage_source_sensitivity.R", encoding = "UTF-8")

# 10. Export tables and figures ----
source("scripts/export_results.R", encoding = "UTF-8")

# 11. Compact report tables and figures ----
source("scripts/report_exhibits.R", encoding = "UTF-8")
