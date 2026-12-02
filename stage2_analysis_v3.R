# 01. Packages, output folders and plot style ------------------------------------------------
packages <- c("ggplot2", "patchwork")
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}
library(ggplot2)
library(patchwork)
library(splines)

output <- "stage2_output"
fig_dir <- file.path(output, "图表")
data_dir <- file.path(output, "过程数据")
model_dir <- file.path(output, "模型与其他")
for (folder in c(fig_dir, data_dir, model_dir)) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}

save_csv <- function(data, name, folder, na = "NA") {
  write.csv(data, file.path(folder, paste0(name, ".csv")),
            row.names = FALSE, na = na)
}
save_table <- function(data, name) save_csv(data, name, fig_dir, na = "")
save_data <- function(data, name) save_csv(data, name, data_dir)
save_plot <- function(plot, name, width = 7, height = 4.5) {
  for (ext in c("png", "pdf")) {
    ggsave(file.path(fig_dir, paste0(name, ".", ext)), plot,
           width = width, height = height, dpi = 300, bg = "white")
  }
}

blue <- "#496B91"
red <- "#B0523C"
grey <- "#8394AB"
model_colors <- c("Model A" = blue, "Model B" = red)
model_labels <- c("Model A" = "A: Enrollment only",
                  "Model B" = "B: Enrollment + first-semester grade")
model_scale <- function(aesthetic = "colour") {
  scale_colour_manual(aesthetics = aesthetic, values = model_colors,
                      breaks = names(model_labels), labels = unname(model_labels))
}
percent <- function(x) sprintf("%.0f%%", 100 * x)
number <- function(x) sprintf("%.3f", x)
format_ci <- function(estimate, lower, upper) {
  ifelse(is.na(estimate), "Not included",
         sprintf("%.3f [%.3f, %.3f]", estimate, lower, upper))
}
format_p <- function(p) {
  ifelse(is.na(p), "", ifelse(p < .001, "<0.001", sprintf("%.3f", p)))
}

theme_set(theme_bw(base_size = 11) + theme(
  panel.grid.minor = element_blank(),
  plot.title.position = "plot",
  plot.title = element_text(face = "bold", size = 13, hjust = .5),
  plot.subtitle = element_text(size = 10, colour = "grey30", hjust = .5),
  plot.caption = element_text(hjust = 0, size = 9, colour = "grey35"),
  axis.text.y = element_text(lineheight = .95),
  plot.margin = margin(8, 12, 8, 10),
  legend.position = "bottom",
  legend.title = element_blank()
))
interval_theme <- theme(legend.position = "none", panel.grid.major.y = element_blank())
annotation_theme <- theme(plot.title.position = "plot",
                          plot.title = element_text(face = "bold", hjust = .5, size = 13))
reference_line <- function(value) {
  geom_vline(xintercept = value, linetype = "dashed", colour = "grey50")
}






# 02. Data preparation and sample selection ------------------------------------------------
raw <- read.csv2("data.csv", dec = ".", check.names = FALSE,
                 fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
variables <- c("Target", "Age at enrollment", "Gender", "Admission grade",
               "Previous qualification (grade)", "Curricular units 1st sem (grade)")
stopifnot(all(variables %in% names(raw)), !anyNA(raw[variables]))

d <- raw[variables]
names(d) <- c("status", "age", "gender", "admission", "prior", "grade")
d$id <- seq_len(nrow(d))
stopifnot(all(d$status %in% c("Dropout", "Graduate", "Enrolled")),
          all(d$gender %in% 0:1), all(d$grade >= 0))

zero_counts <- as.data.frame.matrix(table(d$status, d$grade == 0))
save_data(data.frame(Status = rownames(zero_counts),
                     Positive_grade = zero_counts[[1]], Zero_grade = zero_counts[[2]]),
          "01_Student_counts_by_outcome_and_zero_grade")

d <- subset(d, status != "Enrolled")
d$y <- as.integer(d$status == "Dropout")
d$zero <- as.integer(d$grade == 0)
main <- subset(d, zero == 0)
sample_flow <- data.frame(
  Sample = c("Original dataset", "Dropout or graduate", "Dropout or graduate with positive grades"),
  Students = c(nrow(raw), nrow(d), nrow(main))
)
save_data(sample_flow, "02_Sample_selection_counts")

# 03. Descriptive statistics ------------------------------------------------
describe <- function(data) {
  mean_sd <- function(x) sprintf("%.2f (%.2f)", mean(x), sd(x))
  c(nrow(data), mean_sd(data$age),
    sprintf("%d (%.1f%%)", sum(data$gender), 100 * mean(data$gender)),
    mean_sd(data$admission), mean_sd(data$prior), mean_sd(data$grade))
}
table1 <- data.frame(
  "Student characteristic" = c("Number of students", "Age at enrollment, years: mean (SD)",
                               "Male: n (%)", "Admission grade: mean (SD)",
                               "Previous qualification grade: mean (SD)",
                               "First-semester grade: mean (SD)"),
  "All students" = describe(main),
  "Dropout students" = describe(subset(main, y == 1)),
  "Graduate students" = describe(subset(main, y == 0)),
  check.names = FALSE
)
save_table(table1, "Table01_Student_characteristics_positive_grades")






# 04. Train-test split and standardization ------------------------------------------------
set.seed(7126)
groups <- split(seq_len(nrow(d)), interaction(d$y, d$zero, drop = TRUE))
train_idx <- sort(unlist(lapply(groups, function(i) {
  sample(i, round(0.7 * length(i)))
})))
d$training <- seq_len(nrow(d)) %in% train_idx

cont <- c("age", "admission", "prior", "grade")
reference <- subset(d, training & zero == 0)
mu <- sapply(reference[cont], mean)
sigma <- sapply(reference[cont], sd)
stopifnot(all(sigma > 0))
for (v in cont) {
  d[[paste0(v, "_z")]] <- (d[[v]] - mu[v]) / sigma[v]
}
d$grade_z[d$zero == 1] <- 0

train <- subset(d, training & zero == 0)
test <- subset(d, !training & zero == 0)
full_train <- subset(d, training)
full_test <- subset(d, !training)

save_data(data.frame(Original_row = d$id, Outcome = d$status,
                     Zero_grade = d$zero == 1,
                     Dataset = ifelse(d$training, "Training", "Test")),
          "03_Student_training_and_test_assignments")
save_data(data.frame(Variable = cont, Training_mean = mu, Training_SD = sigma),
          "04_Training_standardization_parameters")

# 05. Fit the logistic regression models ------------------------------------------------
fA <- y ~ age_z + gender + admission_z + prior_z
fB <- update(fA, . ~ . + grade_z)
fit <- function(formula, data) {
  glm(formula, data = data, family = binomial())
}
A <- fit(fA, train)
B <- fit(fB, train)

or_table <- function(model) {
  s <- coef(summary(model))
  z <- qnorm(0.975)
  data.frame(Term = rownames(s), Coefficient = s[, 1], SE = s[, 2],
             OR = exp(s[, 1]), Lower = exp(s[, 1] - z * s[, 2]),
             Upper = exp(s[, 1] + z * s[, 2]), P = s[, 4], row.names = NULL)
}
results_A <- or_table(A)
results_B <- or_table(B)
main_or <- subset(results_B, Term == "grade_z")
term_labels <- c("(Intercept)" = "Intercept", "age_z" = "Age at enrollment",
                 "gender" = "Male vs female", "admission_z" = "Admission grade",
                 "prior_z" = "Previous qualification grade", "grade_z" = "First-semester grade",
                 "zero" = "Zero grade vs average positive grade")





# 06. RQ1: Test-set classification performance ------------------------------------------------
roc_auc <- function(y, p) {
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(rank(p, ties.method = "average")[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

metrics <- function(y, p) {
  auc <- roc_auc(y, p)
  prevalence <- mean(y)
  c(ROC_AUC = auc,
    Lift_AUC = prevalence / 2 + (1 - prevalence) * auc,
    Brier = mean((y - p)^2))
}

auc_difference <- function(y, pA, pB, reps = 2000) {
  set.seed(27126)
  i0 <- which(y == 0)
  i1 <- which(y == 1)
  boot <- replicate(reps, {
    i <- c(sample(i0, length(i0), replace = TRUE),
           sample(i1, length(i1), replace = TRUE))
    roc_auc(y[i], pB[i]) - roc_auc(y[i], pA[i])
  })
  c(Delta = roc_auc(y, pB) - roc_auc(y, pA),
    setNames(as.numeric(quantile(boot, c(.025, .975))), c("Lower", "Upper")))
}

performance <- function(a, b, data) {
  pA <- predict(a, data, type = "response")
  pB <- predict(b, data, type = "response")
  mA <- metrics(data$y, pA)
  mB <- metrics(data$y, pB)
  ci <- auc_difference(data$y, pA, pB)
  data.frame(Metric = names(mA), A = unname(mA), B = unname(mB),
             Difference = unname(mB - mA),
             Delta_lower = c(ci["Lower"], NA, NA),
             Delta_upper = c(ci["Upper"], NA, NA))
}

table2 <- performance(A, B, test)
pA <- predict(A, test, type = "response")
pB <- predict(B, test, type = "response")
save_data(table2, "05_Main_model_performance_full_precision")
save_data(data.frame(Original_row = test$id, Outcome = test$y,
                     Probability_A = pA, Probability_B = pB),
          "06_Test_set_dropout_probabilities")

metric_labels <- c("ROC_AUC" = "ROC-AUC (higher is better)",
                   "Lift_AUC" = "Lift AUC (higher is better)",
                   "Brier" = "Brier score (lower is better)")
auc_row <- subset(table2, Metric == "ROC_AUC")
performance_display <- data.frame(
  "Performance metric" = unname(metric_labels[table2$Metric]),
  "A: Enrollment characteristics only" = number(table2$A),
  "B: Enrollment characteristics + first-semester grade" = number(table2$B),
  "Difference (B minus A)" = sprintf("%+.3f", table2$Difference),
  "95% CI for ROC-AUC difference" = c(sprintf("[%.3f, %.3f]", auc_row$Delta_lower,
                                               auc_row$Delta_upper), "", ""),
  check.names = FALSE
)
save_table(performance_display, "Table02_Test_set_classification_performance")

curve_data <- function(y, p, label) {
  i <- order(p, decreasing = TRUE)
  y <- y[i]
  p <- p[i]
  last <- which(!duplicated(p, fromLast = TRUE))
  data.frame(FPR = c(0, cumsum(1 - y)[last] / sum(1 - y)),
             TPR = c(0, cumsum(y)[last] / sum(y)),
             Fraction = c(0, last / length(y)), Model = label)
}
curves <- rbind(curve_data(test$y, pA, "Model A"),
                curve_data(test$y, pB, "Model B"))
save_data(curves, "07_ROC_and_cumulative_gains_plot_data")

curve_base <- ggplot(curves, aes(y = TPR, colour = Model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  model_scale() +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1))
roc_plot <- curve_base + geom_path(aes(x = FPR), linewidth = .9) +
  labs(title = "(a) ROC curves",
       subtitle = sprintf("AUC: A = %.3f, B = %.3f", table2$A[1], table2$B[1]),
       x = "False positive rate", y = "True positive rate") +
  guides(colour = guide_legend(ncol = 1))
lift_plot <- curve_base + geom_path(aes(x = Fraction), linewidth = .9) +
  labs(title = "(b) Lift (cumulative gains) curves",
       subtitle = sprintf("Area: A = %.3f, B = %.3f", table2$A[2], table2$B[2]),
       x = "Share of students ranked by risk",
       y = "Share of dropout cases identified") +
  guides(colour = guide_legend(ncol = 1))
fig1 <- (roc_plot + lift_plot + plot_layout(guides = "collect") +
           plot_annotation(title = "Dropout classification with and without first-semester grades",
                           caption = "Same held-out test set. Dashed lines indicate random ranking.",
                           theme = annotation_theme)) &
  theme(legend.position = "bottom", legend.text = element_text(size = 9))
save_plot(fig1, "Figure01_ROC_and_lift_curves", 10, 5.8)





# 07. RQ2: Adjusted odds ratios ------------------------------------------------
regression <- merge(results_A, results_B, by = "Term", all = TRUE,
                    sort = FALSE, suffixes = c("_A", "_B"))
regression <- regression[match(c("(Intercept)", "age_z", "gender",
                                 "admission_z", "prior_z", "grade_z"), regression$Term), ]
save_data(regression, "08_Main_logistic_regression_full_precision")
regression_display <- subset(regression, Term != "(Intercept)")
table3 <- data.frame(
  "Predictor (continuous variables per 1 SD)" = unname(term_labels[regression_display$Term]),
  "A: Enrollment only, OR [95% CI]" = with(regression_display, format_ci(OR_A, Lower_A, Upper_A)),
  "A: p-value" = format_p(regression_display$P_A),
  "B: Enrollment + first-semester grade, OR [95% CI]" = with(regression_display, format_ci(OR_B, Lower_B, Upper_B)),
  "B: p-value" = format_p(regression_display$P_B), check.names = FALSE
)
save_table(table3, "Table03_Adjusted_odds_ratios_with_and_without_first_semester_grade")





# 08. Model diagnostics and spline models ------------------------------------------------
vif <- function(model) {
  diag(solve(cor(model.matrix(model)[, -1, drop = FALSE])))
}
checks <- function(model, label) {
  p <- fitted(model)
  cd <- cooks.distance(model)
  data.frame(Model = label, Converged = model$converged, Boundary = model$boundary,
             Max_VIF = max(vif(model)), Max_abs_coef = max(abs(coef(model))),
             Max_SE = max(sqrt(diag(vcov(model)))), Min_probability = min(p),
             Max_probability = max(p), Max_Cook = max(cd),
             Cook_above_4_over_n = sum(cd > 4 / nobs(model)))
}
diagnostics <- rbind(checks(A, "Model A"), checks(B, "Model B"))
save_data(diagnostics, "09_Model_convergence_and_diagnostics")
save_data(data.frame(Predictor = unname(term_labels[names(vif(B))]), VIF = vif(B)),
          "10_Model_B_variance_inflation_factors")

linearity <- function(model, label) {
  terms <- attr(terms(model), "term.labels")
  do.call(rbind, lapply(intersect(paste0(cont, "_z"), terms), function(v) {
    alternative <- fit(reformulate(ifelse(terms == v, paste0("ns(", v, ", df=3)"), terms), "y"), train)
    lr <- anova(model, alternative, test = "Chisq")
    data.frame(Model = label, Variable = v, LR = lr$Deviance[2],
               DF = lr$Df[2], P = lr$`Pr(>Chi)`[2])
  }))
}
linearity_results <- rbind(linearity(A, "Model A"), linearity(B, "Model B"))
linearity_results$Variable <- unname(term_labels[linearity_results$Variable])
save_data(linearity_results, "11_Logit_linearity_likelihood_ratio_tests")

B_influence <- fit(fB, train[-which.max(cooks.distance(B)), ])
influence <- rbind(data.frame(Model = "All positive-grade training records", main_or),
                   data.frame(Model = "Largest Cook's distance removed",
                              subset(or_table(B_influence), Term == "grade_z")))
save_data(influence, "12_Grade_OR_after_removing_most_influential_record")

As <- fit(y ~ ns(age_z, df = 3) + gender + ns(admission_z, df = 3) +
            ns(prior_z, df = 3), train)
Bs <- fit(update(formula(As), . ~ . + ns(grade_z, df = 3)), train)
spline_perf <- performance(As, Bs, test)
save_data(spline_perf, "13_Spline_model_classification_performance")





# 09. Adjusted dropout probabilities ------------------------------------------------
adjusted <- function(model, grade) {
  new_data <- train
  new_data$grade_z <- (grade - mu["grade"]) / sigma["grade"]
  X <- model.matrix(delete.response(terms(model)), new_data,
                    contrasts.arg = model$contrasts, xlev = model$xlevels)
  p <- plogis(drop(X %*% coef(model)))
  gradient <- colMeans(X * (p * (1 - p)))
  se <- sqrt(drop(t(gradient) %*% vcov(model) %*% gradient))
  list(prob = mean(p), gradient = gradient, se = se)
}
q <- as.numeric(quantile(train$grade, c(.05, .25, .75, .95)))
prob_curve <- function(model, label) {
  grades <- seq(q[1], q[4], length.out = 100)
  do.call(rbind, lapply(grades, function(g) {
    a <- adjusted(model, g)
    data.frame(Grade = g, Probability = a$prob,
               Lower = max(0, a$prob - 1.96 * a$se),
               Upper = min(1, a$prob + 1.96 * a$se), Model = label)
  }))
}
linear_label <- "Linear logistic regression (main model)"
spline_label <- "Spline logistic regression (nonlinearity check)"
curve_colors <- setNames(c(red, blue), c(linear_label, spline_label))
curve_labels <- c("Linear model (main)", "Spline model (nonlinearity check)")
curve_scale <- function(aesthetic = "colour") {
  scale_colour_manual(aesthetics = aesthetic, values = curve_colors,
                      breaks = names(curve_colors), labels = curve_labels)
}
prob <- rbind(prob_curve(B, linear_label), prob_curve(Bs, spline_label))
save_data(prob, "14_Adjusted_dropout_probability_plot_data")

fig2 <- ggplot(prob, aes(Grade, Probability, colour = Model, fill = Model)) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper), alpha = .13, colour = NA) +
  geom_line(linewidth = 1) +
  curve_scale() + curve_scale("fill") +
  scale_y_continuous(labels = percent) + coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Adjusted dropout probability by first-semester grade",
       subtitle = "Positive grades only, averaged over enrollment characteristics",
       x = "First-semester grade (original 0-20 scale)", y = "Estimated probability of dropout",
       caption = "Shading: pointwise 95% confidence intervals. Grade range: training P5-P95.") +
  guides(colour = guide_legend(ncol = 1), fill = guide_legend(ncol = 1))
save_plot(fig2, "Figure02_Adjusted_dropout_probability_by_grade", 7.8, 5.5)

contrast <- function(model, label) {
  low <- adjusted(model, q[2])
  high <- adjusted(model, q[3])
  gradient <- high$gradient - low$gradient
  delta <- high$prob - low$prob
  se <- sqrt(drop(t(gradient) %*% vcov(model) %*% gradient))
  data.frame(Model = label, Grade_low = q[2], Grade_high = q[3],
             Prob_low = low$prob, Prob_high = high$prob,
             Difference = delta, Lower = delta - 1.96 * se, Upper = delta + 1.96 * se)
}
contrasts <- rbind(contrast(B, linear_label), contrast(Bs, spline_label))
save_data(contrasts, "15_Adjusted_probability_contrasts_P25_vs_P75")





# 10. Probability calibration ------------------------------------------------
calibrate <- function(y, p, label) {
  group <- ceiling(rank(p, ties.method = "first") * 10 / length(p))
  a <- aggregate(cbind(Predicted = p, Observed = y), list(Group = group), mean)
  a$N <- as.integer(table(group)[as.character(a$Group)])
  a$Model <- label
  a
}
cal <- rbind(calibrate(test$y, pA, "Model A"), calibrate(test$y, pB, "Model B"))
save_data(cal, "16_Calibration_plot_data_test_deciles")
fig3 <- ggplot(cal, aes(Predicted, Observed, colour = Model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = .8) + geom_point(size = 2.4) +
  model_scale() +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Calibration of estimated dropout probabilities",
       subtitle = "Held-out test set, 10 groups per model",
       x = "Mean estimated dropout probability", y = "Observed dropout proportion",
       caption = "Dashed line: perfect calibration.") +
  guides(colour = guide_legend(ncol = 1))
save_plot(fig3, "Figure03_Calibration_of_dropout_probabilities", 7, 6)





# 11. Zero-grade sensitivity analysis ------------------------------------------------
A0 <- fit(fA, full_train)
B0 <- fit(update(fB, . ~ . + zero), full_train)
zero_perf <- performance(A0, B0, full_test)
same_test_perf <- performance(A0, B0, test)
zero_or <- or_table(B0)
save_data(zero_perf, "17_Zero_included_models_full_test_performance")
save_data(same_test_perf, "18_Zero_included_models_positive_test_performance")
save_data(zero_or, "19_Zero_included_logistic_regression_full_precision")

robust_row <- function(label, model, perf, data) {
  g <- subset(or_table(model), Term == "grade_z")
  a <- subset(perf, Metric == "ROC_AUC")
  data.frame(Analysis = label, Training_N = nobs(model), Test_N = nrow(data),
             Test_prevalence = mean(data$y), Grade_OR = g$OR,
             OR_lower = g$Lower, OR_upper = g$Upper,
             Delta_AUC = a$Difference, Delta_lower = a$Delta_lower, Delta_upper = a$Delta_upper)
}
robust <- rbind(
  robust_row("Zero grades excluded, positive-grade test set", B, table2, test),
  robust_row("Zero grades included, full test set", B0, zero_perf, full_test),
  robust_row("Zero grades included, positive-grade test set", B0, same_test_perf, test)
)
save_data(robust, "20_Zero_grade_sensitivity_summary")
robust_display <- data.frame(
  "Training sample" = c("Zero grades excluded", "Zero grades included", "Zero grades included"),
  "Test sample" = c("Positive grades only", "All grades", "Positive grades only"),
  "Training N" = robust$Training_N, "Test N" = robust$Test_N,
  "Positive-grade OR [95% CI]" = with(robust, format_ci(Grade_OR, OR_lower, OR_upper)),
  "ROC-AUC gain [95% CI]" = with(robust, format_ci(Delta_AUC, Delta_lower, Delta_upper)),
  check.names = FALSE
)
save_table(robust_display, "SupplementTable01_Zero_grade_sensitivity_results")





# 12. Comparison with the original study ------------------------------------------------
original <- data.frame(
  Study = paste("Original study - Chile, University", c(1, 2, 3, 4, 5, 7, 8)),
  OR = c(.32, .96, .27, .34, .16, .21, .30),
  SE_OR = c(.04, .13, .02, .04, .03, .02, .03),
  Lift_A = c(.64, .61, .60, .59, .60, .59, .61),
  Lift_B = c(.78, .61, .74, .76, .74, .74, .82)
)
original$Lower <- exp(log(original$OR) - 1.96 * original$SE_OR / original$OR)
original$Upper <- exp(log(original$OR) + 1.96 * original$SE_OR / original$OR)
original$CI_type <- "Approximate from published OR and SE"
ours <- data.frame(Study = "Present study - Portugal", OR = main_or$OR,
                   SE_OR = main_or$OR * main_or$SE,
                   Lift_A = table2$A[table2$Metric == "Lift_AUC"],
                   Lift_B = table2$B[table2$Metric == "Lift_AUC"],
                   Lower = main_or$Lower, Upper = main_or$Upper,
                   CI_type = "Wald from log-odds coefficient")
table4 <- rbind(original, ours)
table4$Delta_Lift <- table4$Lift_B - table4$Lift_A
save_data(table4, "21_Original_and_present_study_comparison_full_precision")
comparison_display <- data.frame(
  "Study and institution" = table4$Study,
  "First-semester grade OR per SD [95% CI]" = with(table4, format_ci(OR, Lower, Upper)),
  "Lift AUC: before adding grade" = number(table4$Lift_A),
  "Lift AUC: after adding grade" = number(table4$Lift_B),
  "Lift AUC gain" = sprintf("%+.3f", table4$Delta_Lift), check.names = FALSE
)
save_table(comparison_display, "Table04_Comparison_with_original_Chilean_study")

comparison <- table4
institution_labels <- c(paste("Original: University", c(1, 2, 3, 4, 5, 7, 8)),
                        "Present: Portugal")
comparison$Institution <- factor(institution_labels, levels = rev(institution_labels))
comparison$Source <- c(rep("Original study", nrow(original)), "Present study")
source_colors <- c("Original study" = grey, "Present study" = red)
original_or_plot <- ggplot(comparison, aes(OR, Institution, colour = Source)) +
  reference_line(1) +
  geom_segment(aes(x = Lower, xend = Upper, yend = Institution), linewidth = .9) +
  geom_point(size = 2.8) + scale_colour_manual(values = source_colors) +
  scale_x_log10(breaks = c(.1, .2, .5, 1, 2)) +
  labs(title = "(a) First-semester grade OR", x = "Adjusted OR per 1 SD (log scale)", y = NULL) +
  interval_theme
original_lift_plot <- ggplot(comparison, aes(Delta_Lift, Institution, fill = Source)) +
  geom_col(width = .55) +
  geom_text(aes(label = sprintf("%+.3f", Delta_Lift)), hjust = -.15, size = 3.3) +
  scale_fill_manual(values = source_colors) +
  scale_x_continuous(limits = c(0, max(comparison$Delta_Lift) + .045)) +
  labs(title = "(b) Gain in Lift AUC", x = "Lift AUC gain after adding grade", y = NULL) +
  theme(legend.position = "none", axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        panel.grid.major.y = element_blank())
fig4 <- original_or_plot + original_lift_plot + plot_layout(widths = c(1.45, 1)) +
  plot_annotation(title = "First-semester grades: Chile vs Portugal",
                  caption = paste("Original: Von Hippel & Hofflinger (2021), Tables 2-3. University 6 had no first-semester GPA.",
                                  "OR intervals: approximate 95% CI for original study, Wald 95% CI for present study.",
                                  "Different outcomes, samples and validation designs. Comparison is descriptive.", sep = "\n"),
                  theme = annotation_theme)
save_plot(fig4, "Figure04_Original_vs_present_study_OR_and_lift_gain", 10.5, 5.7)





# 13. Supplementary figures ------------------------------------------------
bar_data <- rbind(data.frame(Metric = table2$Metric, Model = "Model A", Value = table2$A),
                  data.frame(Metric = table2$Metric, Model = "Model B", Value = table2$B))
bar_data$Metric <- factor(unname(metric_labels[bar_data$Metric]), levels = unname(metric_labels))
bar_data$Model <- factor(bar_data$Model, levels = c("Model B", "Model A"))
metric_plot <- ggplot(bar_data, aes(Value, Model, fill = Model)) +
  geom_col(width = .55) + geom_text(aes(label = number(Value)), hjust = -.15, size = 3.7) +
  facet_wrap(~ Metric, ncol = 1) + model_scale("fill") +
  scale_y_discrete(labels = c("Model A" = "A", "Model B" = "B")) +
  scale_x_continuous(limits = c(0, 1.03), breaks = seq(0, 1, .25)) +
  labs(title = "Classification with and without first-semester grades",
       subtitle = "Same held-out test set for both models", x = "Metric value", y = NULL) +
  guides(fill = guide_legend(ncol = 1)) + theme(panel.grid.major.y = element_blank())
save_plot(metric_plot, "SupplementFigure01_Classification_metrics_bar_comparison", 8, 6.2)

forest <- subset(results_B, Term != "(Intercept)")
forest$Predictor <- factor(unname(term_labels[forest$Term]),
                           levels = rev(unname(term_labels[forest$Term])))
forest$Focus <- ifelse(forest$Term == "grade_z", "First-semester grade", "Enrollment characteristics")
forest_plot <- ggplot(forest, aes(OR, Predictor, colour = Focus)) +
  reference_line(1) +
  geom_segment(aes(x = Lower, xend = Upper, yend = Predictor), linewidth = .9) +
  geom_point(size = 3) + geom_text(aes(x = Upper, label = number(OR)), hjust = -.3,
                                  size = 3.6, show.legend = FALSE) +
  scale_colour_manual(values = c("First-semester grade" = red, "Enrollment characteristics" = blue)) +
  scale_x_log10(breaks = c(.25, .5, 1, 2, 4), limits = c(.25, 4)) +
  scale_y_discrete(labels = function(x) gsub("Previous qualification grade",
                                             "Previous qualification\ngrade", x)) +
  labs(title = "Adjusted odds ratios for dropout (Model B)",
       subtitle = "Enrollment characteristics and first-semester grade",
       x = "Odds ratio (log scale)", y = NULL,
       caption = "95% Wald CIs. Continuous predictors per 1 training SD.\nFemale is the reference for gender.") +
  interval_theme
save_plot(forest_plot, "SupplementFigure02_Model_B_adjusted_odds_ratio_forest", 8.2, 4.4)

delta_data <- rbind(auc_row, subset(spline_perf, Metric == "ROC_AUC"),
                    subset(same_test_perf, Metric == "ROC_AUC"))
delta_labels <- c("Linear models\n(zero grades excluded)",
                  "Spline models\n(zero grades excluded)",
                  "Linear models\n(zero grades included)")
delta_data$Analysis <- factor(delta_labels, levels = rev(delta_labels))
delta_data$Focus <- c("Main analysis", "Robustness check", "Robustness check")
delta_plot <- ggplot(delta_data, aes(Difference, Analysis, colour = Focus)) +
  reference_line(0) +
  geom_segment(aes(x = Delta_lower, xend = Delta_upper, yend = Analysis), linewidth = 1) +
  geom_point(size = 3) + geom_text(aes(label = sprintf("%+.3f", Difference)),
                                  vjust = -1, size = 3.6, show.legend = FALSE) +
  scale_colour_manual(values = c("Main analysis" = red, "Robustness check" = blue)) +
  scale_x_continuous(expand = expansion(mult = c(.05, .12))) +
  labs(title = "ROC-AUC gain from adding first-semester grades",
       subtitle = sprintf("Same positive-grade test set (n = %d). Labels refer to training samples.",
                          nrow(test)),
       x = "ROC-AUC gain (with grade minus without grade)", y = NULL,
       caption = "95% paired stratified bootstrap CIs (2,000 resamples, fixed models).\nThe zero-included model also adds a zero-grade indicator.") +
  interval_theme
save_plot(delta_plot, "SupplementFigure03_ROC_AUC_gain_and_robustness_intervals", 8.4, 4.2)

zero_plot_data <- robust[1:2, ]
zero_plot_data$Sample <- factor(c("Zero-grade students excluded", "Zero-grade students included"),
                                levels = c("Zero-grade students included", "Zero-grade students excluded"))
zero_plot <- ggplot(zero_plot_data, aes(Grade_OR, Sample, colour = Sample)) +
  geom_segment(aes(x = OR_lower, xend = OR_upper, yend = Sample), linewidth = 1) +
  geom_point(size = 3.2) + geom_text(aes(label = number(Grade_OR)), vjust = -1.05,
                                    size = 3.7, show.legend = FALSE) +
  scale_colour_manual(values = c("Zero-grade students excluded" = red, "Zero-grade students included" = blue)) +
  reference_line(1) +
  scale_x_continuous(breaks = seq(.4, 1, .1), limits = c(.35, 1.05)) +
  scale_y_discrete(labels = function(x) sub("students ", "students\n", x)) +
  labs(title = "Grade-dropout association with and without zero grades",
       subtitle = "Positive-grade association on the same scale",
       x = "Adjusted OR per 1 SD increase in positive grade", y = NULL,
       caption = "95% Wald confidence intervals. Dashed line: OR = 1 (no association).") +
  interval_theme
save_plot(zero_plot, "SupplementFigure04_Grade_OR_excluding_vs_including_zero_grades", 7.7, 3.6)

prob_difference <- contrasts
prob_difference$Model <- factor(prob_difference$Model, levels = rev(c(linear_label, spline_label)))
prob_difference_plot <- ggplot(prob_difference, aes(100 * Difference, Model, colour = Model)) +
  reference_line(0) +
  geom_segment(aes(x = 100 * Lower, xend = 100 * Upper, yend = Model), linewidth = 1) +
  geom_point(size = 3) + geom_text(aes(label = sprintf("%+.1f pp", 100 * Difference)),
                                  vjust = -1.05, size = 3.6, show.legend = FALSE) +
  curve_scale() +
  scale_y_discrete(labels = c(
    "Linear logistic regression (main model)" = "Linear model\n(main)",
    "Spline logistic regression (nonlinearity check)" = "Spline model\n(nonlinearity check)")) +
  labs(title = "Adjusted dropout probability difference",
       subtitle = sprintf("Training grade P75 (%.2f) minus P25 (%.2f)", q[3], q[2]),
       x = "Estimated probability difference (percentage points)", y = NULL,
       caption = "95% delta-method CIs. Averaged over positive-grade training students.") +
  interval_theme
save_plot(prob_difference_plot, "SupplementFigure05_Adjusted_probability_difference_linear_vs_spline", 8, 3.6)





# 14. Save models and results ------------------------------------------------
saveRDS(list(train = train, test = test, full_train = full_train, full_test = full_test,
             center = mu, scale = sigma, model_A = A, model_B = B,
             spline_A = As, spline_B = Bs, model_A0 = A0, model_B0 = B0),
        file.path(model_dir, "stage2_models.rds"))
capture.output(sessionInfo(), file = file.path(model_dir, "R_and_package_versions.txt"))

summary_results <- list(
  "SAMPLE SELECTION" = sample_flow,
  "TRAINING AND TEST SAMPLE COUNTS" = with(d, table(training, zero, status)),
  "RQ1: CLASSIFICATION PERFORMANCE" = table2,
  "RQ2: FIRST-SEMESTER GRADE OR" = main_or,
  "MODEL CHECKS" = diagnostics,
  "LINEARITY CHECKS" = linearity_results,
  "SPLINE MODEL PERFORMANCE" = spline_perf,
  "ADJUSTED PROBABILITY CONTRASTS" = contrasts,
  "ZERO-GRADE SENSITIVITY" = robust,
  "ORIGINAL STUDY COMPARISON" = table4
)
capture.output({
  for (title in names(summary_results)) {
    cat("\n", title, "\n", sep = "")
    print(summary_results[[title]], row.names = FALSE)
  }
}, file = file.path(model_dir, "Stage2_results_summary.txt"))

writeLines(c(
  "Table01: positive-grade students recorded as dropout or graduate. Continuous variables are mean (SD).",
  "Table02: held-out positive-grade test set. Difference = Model B minus Model A. ROC-AUC CI uses 2,000 paired stratified bootstrap resamples of fixed model predictions.",
  "Table03: Wald 95% CI. Continuous variables are per 1 positive-grade training SD. Gender is male versus female. Full precision and intercept in process data 08.",
  sprintf("First-semester grade training SD = %.6f points.", sigma["grade"]),
  "Table04/Figure04: original source Von Hippel & Hofflinger (2021), DOI 10.1080/1360080X.2020.1739800, Tables 2 and 3. Original OR intervals approximate from rounded OR and SE. Original and present studies differ in outcomes, samples and validation. Compare descriptively. University 6 lacks semester 1 GPA.",
  "SupplementTable01: the two zero-included rows use the same fitted models but different test samples. Compare AUC gains directly only on the same test sample.",
  "Figure files: PNG (300 dpi) and PDF. Supplement figures are optional, not required in the report.",
  "Full precision statistics and plotting data are in the process-data directory."
), file.path(model_dir, "Table_and_figure_notes.txt"))

print(table2, row.names = FALSE)
print(main_or, row.names = FALSE)
message("Stage 2 complete. See stage2_output.")
