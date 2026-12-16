# =============================================================================
# The Isolated Self: analyses for the revised manuscript (round 2)
#
# Run: open this file in RStudio and click "Source" (or run
#      Rscript Data_analysis_R2.R from this folder).
# Inputs (same folder as this script, no other paths are used):
#   Self_Prior_data_cleaned.xlsx   sheet "Self_Prior_data_cleaned", 113 participants
#   task_order_by_participant.csv  task order per participant (columns ID, pos_person, ...)
# Outputs: folder "results" next to this script (created if missing).
#
# Corrections made in this version (see README_R2.txt):
#   1. Reward accuracy prioritisation recomputed as match accuracy minus
#      no-reward match accuracy (codes: 0 = no reward, 1 = medium reward, 2 = high reward).
#   2. PANAS scores taken from Pos_PANAS / Neg_PANAS (the values in Table 1).
#   3. Loneliness analysed as the total score of the three UCLA items.
#   4. Round-2 analyses added (task order, internal consistency, Table S1).
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(afex)
  library(emmeans)
  library(effectsize)
  library(lmerTest)
  library(car)
  library(ggplot2)
  library(BayesFactor)
  library(gridExtra)
})
if (!interactive()) pdf(NULL)   # no stray Rplots.pdf when run with Rscript

# ---- Locate this script's folder (works with Source, Rscript or knitting) ----
script_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) NULL)
if (is.null(script_dir)) {
  arg <- grep("^--file=", commandArgs(), value = TRUE)
  script_dir <- if (length(arg)) dirname(normalizePath(sub("^--file=", "", arg[1]))) else getwd()
}
setwd(script_dir)

data_file  <- "Self_Prior_data_cleaned.xlsx"
order_file <- "task_order_by_participant.csv"
for (f in c(data_file, order_file)) {
  if (!file.exists(f)) stop("File not found next to the script: ", f)
}

out_dir <- "results"
dir.create(out_dir, showWarnings = FALSE)
save_csv <- function(x, section, name) {
  d <- file.path(out_dir, section)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  write.csv(x, file.path(d, paste0(name, ".csv")), row.names = FALSE)
}
options(contrasts = c("contr.sum", "contr.poly"))
set.seed(20260929)

# =============================================================================
# 0. Data
# =============================================================================
data <- suppressMessages(read_excel(data_file, sheet = "Self_Prior_data_cleaned"))
names(data)[1] <- "ID"
stopifnot(nrow(data) == 113, !anyDuplicated(data$ID), all(data$Cyber %in% c(1, 2)))

task_order <- read.csv(order_file)
stopifnot(all(data$ID %in% task_order$ID))

data <- data %>%
  left_join(select(task_order, ID, pos_person, pos_valence, pos_reward), by = "ID") %>%
  mutate(
    Cyber_group = factor(if_else(Cyber == 1, "Included", "Excluded"),
                         levels = c("Included", "Excluded")),
    g = if_else(Cyber_group == "Excluded", 0.5, -0.5),   # effect code: Included -0.5, Excluded +0.5
    # Correction 1: reward accuracy prioritisation (match trials, no-reward baseline)
    Bias_ACC_R_High = TR_Ma2_Acc - TR_Ma0_Acc,
    Bias_ACC_R_Med  = TR_Ma1_Acc - TR_Ma0_Acc,
    # Correction 2: PANAS scores as reported in Table 1
    Positive_Affect_z = as.numeric(scale(Pos_PANAS)),
    Negative_Affect_z = as.numeric(scale(Neg_PANAS)),
    # Correction 3: total loneliness (sum of the three items, range 3-9), mean-centred
    UCLA_total   = as.numeric(UCLA),
    UCLA_total_c = UCLA_total - mean(UCLA_total)
  )
stopifnot(all(abs(data$UCLA_total - (data$Rel_UCLA + data$Soc_UCLA + data$Isol_UCLA)) < 1e-9))

tasks <- tribble(
  ~Task,           ~Primary,      ~Secondary,      ~RT1,    ~RT2,    ~ACC1,              ~ACC2,
  "Personal Task", "Self",        "Friend",        "SPM1",  "FPM1",  "Bias_ACC_Self",    "Bias_ACC_Friend",
  "Reward Task",   "High reward", "Medium reward", "HRPM1", "MRPM1", "Bias_ACC_R_High",  "Bias_ACC_R_Med",
  "Emotion Task",  "Happy",       "Sad",           "HaPM1", "SaPM1", "Bias_ACC_Happy",   "Bias_ACC_Sad"
)

ci_summary <- function(x, value, groups) {
  x %>% group_by(across(all_of(groups))) %>%
    summarise(N = sum(!is.na(.data[[value]])), Mean = mean(.data[[value]], na.rm = TRUE),
              SD = sd(.data[[value]], na.rm = TRUE), .groups = "drop") %>%
    mutate(SE = SD / sqrt(N), CI_low = Mean - qt(.975, N - 1) * SE, CI_high = Mean + qt(.975, N - 1) * SE)
}

# =============================================================================
# 1. Participants: sensitivity analysis (Methods)
# =============================================================================
n1 <- sum(data$Cyber_group == "Included"); n2 <- sum(data$Cyber_group == "Excluded")
power_at <- function(d) {
  df <- n1 + n2 - 2; ncp <- d * sqrt(n1 * n2 / (n1 + n2)); crit <- qt(.975, df)
  pt(-crit, df, ncp) + 1 - pt(crit, df, ncp)
}
d_min <- uniroot(function(d) power_at(d) - .80, c(.01, 2))$root
save_csv(tibble(n_included = n1, n_excluded = n2, alpha = .05, power = .80,
                min_detectable_d = d_min, f = d_min / 2), "01_methods", "sensitivity_analysis")

# A priori sample size (G*Power: ANOVA, repeated measures, within-between interaction;
# 2 groups, 4 measurements, f = 0.25, r = .50, alpha = .05, power = .95, nonsphericity correction 1)
gpower_power <- function(N, f = .25, k = 2, m = 4, rho = .5, alpha = .05, eps = 1) {
  lambda <- f^2 * N * m * eps / (1 - rho)
  df1 <- (k - 1) * (m - 1) * eps; df2 <- (N - k) * (m - 1) * eps
  1 - pf(qf(1 - alpha, df1, df2), df1, df2, ncp = lambda)
}
N_apriori <- 4
while (gpower_power(N_apriori) < .95) N_apriori <- N_apriori + 1
save_csv(tibble(groups = 2, measurements = 4, f = .25, r = .50, alpha = .05, power_target = .95,
                nonsphericity = 1, N_total = N_apriori, achieved_power = gpower_power(N_apriori)),
         "01_methods", "a_priori_sample_size")

# =============================================================================
# 2. Questionnaires: internal consistency of the 3-item loneliness scale (Methods)
# =============================================================================
items <- as.matrix(data[, c("Rel_UCLA", "Soc_UCLA", "Isol_UCLA")])
k <- ncol(items); n <- nrow(items)
alpha <- k / (k - 1) * (1 - sum(apply(items, 2, var)) / var(rowSums(items)))
alpha_ci <- 1 - (1 - alpha) * qf(c(.975, .025), n - 1, (n - 1) * (k - 1))   # Feldt interval
save_csv(tibble(n = n, items = k, cronbach_alpha = alpha, CI_low = alpha_ci[1], CI_high = alpha_ci[2]),
         "01_methods", "ucla_internal_consistency")

# =============================================================================
# 3. Overall task accuracy (Data analysis section; test trials, match + mismatch)
# =============================================================================
overall_acc <- tibble(
  Task = c("Person", "Emotion", "Reward"),
  prefix = c("TS", "TV", "TR")
) %>% rowwise() %>% mutate(
  x = list(rowMeans(as.matrix(data[, grep(paste0("^", prefix, "_M[ai].*_Acc$"), names(data))]))),
  Mean = mean(x), SD = sd(x)
) %>% ungroup() %>% select(Task, Mean, SD)
save_csv(overall_acc, "01_methods", "overall_task_accuracy")

# =============================================================================
# 4. Table 1: sample characteristics
# =============================================================================
table1 <- bind_rows(lapply(c("AGE", "Pos_PANAS", "Neg_PANAS", "UCLA_total"), function(v) {
  ci_summary(data, v, "Cyber_group") %>% mutate(Variable = v, .before = 1)
}))
save_csv(table1, "02_table1", "table1_descriptives")
save_csv(count(data, Cyber_group, Gender) %>% group_by(Cyber_group) %>%
           mutate(Percent = 100 * n / sum(n)) %>% ungroup(), "02_table1", "table1_sex")
table1_tests <- bind_rows(lapply(c("Pos_PANAS", "Neg_PANAS", "UCLA_total"), function(v) {
  t1 <- t.test(data[[v]][data$Cyber_group == "Included"], data[[v]][data$Cyber_group == "Excluded"],
               var.equal = TRUE)
  tibble(Variable = v, t = unname(t1$statistic), df = unname(t1$parameter), p = t1$p.value)
}))
save_csv(table1_tests, "02_table1", "table1_group_tests")

# =============================================================================
# 5. Cyberball manipulation checks
# =============================================================================
toss_test <- t.test(perc_toss ~ Cyber_group, data = data, var.equal = FALSE)
toss_d <- as.data.frame(cohens_d(perc_toss ~ Cyber_group, data = data, pooled_sd = TRUE))
save_csv(bind_cols(ci_summary(data, "perc_toss", "Cyber_group") %>%
                     select(Cyber_group, Mean, SD) %>% pivot_wider(names_from = Cyber_group, values_from = c(Mean, SD)),
                   tibble(t = unname(toss_test$statistic), df = unname(toss_test$parameter),
                          p = toss_test$p.value, Cohen_d = toss_d$Cohens_d)),
         "03_manipulation", "toss_percentage_welch")
manip <- data %>% transmute(
  Cyber_group,
  Toss = factor(if_else(perc_toss < 33, "Fewer than equal share (<33%)", "Equal share or more (>=33%)")),
  Inclusion = factor(`2a`), Ignored = factor(`2b`))
manip_tests <- bind_rows(lapply(c("Toss", "Inclusion", "Ignored"), function(v) {
  tb <- table(manip$Cyber_group, manip[[v]])
  ch <- chisq.test(tb, correct = FALSE)
  cv <- as.data.frame(cramers_v(tb, ci = .95))
  tibble(Variable = v, N = sum(tb), chi_square = unname(ch$statistic), df = unname(ch$parameter),
         p = ch$p.value, Cramers_V = cv$Cramers_v, CI_low = cv$CI_low, CI_high = cv$CI_high)
}))
manip_counts <- bind_rows(lapply(c("Toss", "Inclusion", "Ignored"), function(v) {
  as.data.frame(table(Cyber_group = manip$Cyber_group, Response = manip[[v]])) %>%
    group_by(Cyber_group) %>% mutate(Percent = 100 * Freq / sum(Freq)) %>% ungroup() %>%
    mutate(Variable = v, .before = 1)
}))
save_csv(manip_tests, "03_manipulation", "manipulation_chi_square")
save_csv(manip_counts, "03_manipulation", "manipulation_counts")

# =============================================================================
# 6. Task ANOVAs: Cyber-group x Association, RT and accuracy (Figures 2 and 3)
#    BH across the three omnibus effects within task and outcome.
# =============================================================================
fit_task <- function(task, measure) {
  cols <- if (measure == "RT") c(task$RT1, task$RT2) else c(task$ACC1, task$ACC2)
  mult <- if (measure == "RT") 1 else 100
  long <- data %>% select(ID, Cyber_group, all_of(cols)) %>%
    pivot_longer(all_of(cols), names_to = "Score", values_to = "Value") %>%
    mutate(Value = Value * mult,
           BiasType = factor(Score, levels = cols, labels = c(task$Primary, task$Secondary)))
  fit <- aov_ez(id = "ID", dv = "Value", data = long, between = "Cyber_group", within = "BiasType",
                type = 3, factorize = FALSE, return = "afex_aov")
  a <- as.data.frame(anova(fit, correction = "none", es = "pes"))
  anova_tab <- tibble(Task = task$Task, Measure = measure, Effect = rownames(a),
                      df_num = a[["num Df"]], df_den = a[["den Df"]], F = a$F,
                      p = a[["Pr(>F)"]], partial_eta_sq = a$pes) %>%
    mutate(p_BH = p.adjust(p, "BH"))
  ctr <- function(grid, interaction = FALSE) {
    r <- if (interaction) contrast(grid, interaction = "pairwise") else pairs(grid)
    as_tibble(as.data.frame(summary(r, infer = TRUE, adjust = "none")))
  }
  contrasts <- bind_rows(
    ctr(emmeans(fit, ~ BiasType)) %>% mutate(Scope = "Association (main effect)",
                                             p_BH = anova_tab$p_BH[anova_tab$Effect == "BiasType"]),
    ctr(emmeans(fit, ~ Cyber_group | BiasType)) %>% mutate(Scope = "Group at each association") %>%
      mutate(p_BH = p.adjust(p.value, "BH")),
    ctr(emmeans(fit, ~ BiasType | Cyber_group)) %>% mutate(Scope = "Association within each group") %>%
      mutate(p_BH = p.adjust(p.value, "BH")),
    ctr(emmeans(fit, ~ Cyber_group * BiasType), interaction = TRUE) %>%
      mutate(Scope = "Interaction contrast",
             p_BH = anova_tab$p_BH[anova_tab$Effect == "Cyber_group:BiasType"])
  ) %>% mutate(Task = task$Task, Measure = measure, .before = 1)
  desc <- ci_summary(long, "Value", c("Cyber_group", "BiasType")) %>%
    mutate(Task = task$Task, Measure = measure, .before = 1)
  wide <- long %>% select(ID, Cyber_group, BiasType, Value) %>%
    pivot_wider(names_from = BiasType, values_from = Value) %>%
    mutate(Diff = .data[[task$Primary]] - .data[[task$Secondary]])
  d_between <- long %>% group_by(BiasType) %>%
    group_modify(~ as.data.frame(cohens_d(Value ~ Cyber_group, data = .x))) %>% ungroup() %>%
    mutate(Scope = "Group at each association")
  d_assoc <- tibble(Scope = "Association across groups",
                    Cohens_d = mean(wide$Diff) / sd(wide$Diff))
  d_within <- wide %>% group_by(Cyber_group) %>%
    summarise(Cohens_d = mean(Diff) / sd(Diff), .groups = "drop") %>%
    mutate(Scope = "Association within each group")
  effects <- bind_rows(d_between, d_assoc, d_within) %>% mutate(Task = task$Task, Measure = measure, .before = 1)
  marginal <- as_tibble(as.data.frame(emmeans(fit, ~ BiasType))) %>%
    mutate(Task = task$Task, Measure = measure, .before = 1)
  list(anova = anova_tab, contrasts = contrasts, descriptives = desc, effects = effects, marginal = marginal)
}
task_res <- list()
for (m in c("Accuracy", "RT")) for (i in seq_len(nrow(tasks))) task_res[[paste(m, i)]] <- fit_task(tasks[i, ], m)
for (tab in c("anova", "contrasts", "descriptives", "effects", "marginal")) {
  save_csv(bind_rows(lapply(task_res, `[[`, tab)), "04_task_anovas", paste0("task_", tab))
}

# Friend-over-Stranger prioritisation within each group (one-sample t-tests on FPM1)
friend_stranger <- data %>% group_by(Cyber_group) %>%
  summarise(N = n(), Mean = mean(FPM1), t = t.test(FPM1)$statistic, df = N - 1,
            p = t.test(FPM1)$p.value, dz = mean(FPM1) / sd(FPM1), .groups = "drop")
save_csv(friend_stranger, "04_task_anovas", "friend_vs_stranger_one_sample")

# =============================================================================
# 7. Person-task RT interaction: robustness analyses
# =============================================================================
gap <- data$SPM1 - data$FPM1
inc <- gap[data$Cyber_group == "Included"]; exc <- gap[data$Cyber_group == "Excluded"]
welch <- t.test(inc, exc, var.equal = FALSE)
B <- 50000L
boot <- replicate(B, mean(sample(inc, replace = TRUE)) - mean(sample(exc, replace = TRUE)))
studentized <- function(x, y) (mean(x) - mean(y)) / sqrt(var(x) / length(x) + var(y) / length(y))
obs <- studentized(inc, exc); pooled_gap <- c(inc, exc)
set.seed(20260930)
perm <- replicate(B, { idx <- sample.int(length(pooled_gap), length(inc))
                       abs(studentized(pooled_gap[idx], pooled_gap[-idx])) >= abs(obs) })
influence <- sapply(seq_len(nrow(data)), function(i) {
  keep <- seq_len(nrow(data)) != i
  x <- gap[keep & data$Cyber_group == "Included"]; y <- gap[keep & data$Cyber_group == "Excluded"]
  c(estimate = mean(x) - mean(y), p = t.test(x, y, var.equal = TRUE)$p.value)
})
save_csv(tibble(
  Estimate_ms = mean(inc) - mean(exc), Welch_t = unname(welch$statistic), Welch_df = unname(welch$parameter),
  Welch_p = welch$p.value, Permutation_p = (sum(perm) + 1) / (B + 1),
  Bootstrap_CI_low = unname(quantile(boot, .025)), Bootstrap_CI_high = unname(quantile(boot, .975)),
  Influence_min_estimate = min(influence["estimate", ]), Influence_max_p = max(influence["p", ]),
  Resamples = B), "05_robustness", "personal_RT_interaction_robustness")

# Cross-domain comparison: Stranger-Self, No reward-High reward, Neutral-Happy
domains <- c("Personal", "Reward", "Emotion")
cross_long <- bind_rows(lapply(seq_len(nrow(tasks)), function(i) {
  transmute(data, ID, Cyber_group, Task = domains[i], Prioritisation = .data[[tasks$RT1[i]]])
})) %>% mutate(Task = factor(Task, levels = domains))
cross_fit <- aov_ez(id = "ID", dv = "Prioritisation", data = cross_long, between = "Cyber_group",
                    within = "Task", type = 3, factorize = FALSE,
                    anova_table = list(correction = "GG", es = "pes"))
ca <- as.data.frame(cross_fit$anova_table)
save_csv(tibble(Effect = rownames(ca), df_num = ca[["num Df"]], df_den = ca[["den Df"]], F = ca$F,
                p_GG = ca[["Pr(>F)"]], partial_eta_sq = ca$pes), "05_robustness", "cross_domain_anova")
cells <- emmeans(cross_fit, ~ Cyber_group * Task); grid <- as.data.frame(cells)
gv <- lapply(domains, function(t) as.numeric(grid$Task == t & grid$Cyber_group == "Included") -
                                     as.numeric(grid$Task == t & grid$Cyber_group == "Excluded"))
cross_ctr <- as_tibble(as.data.frame(summary(contrast(cells, list(
  "Personal vs Reward" = gv[[1]] - gv[[2]], "Personal vs Emotion" = gv[[1]] - gv[[3]],
  "Reward vs Emotion" = gv[[2]] - gv[[3]]), adjust = "none"), infer = TRUE))) %>%
  mutate(p_Holm = p.adjust(p.value, "holm"))
save_csv(cross_ctr, "05_robustness", "cross_domain_contrasts")

# Round 2 (Reviewer 2, Comment 1): participants who completed the Person task first
welch_row <- function(x, grp, label) {
  a <- x[grp == "Included"]; b <- x[grp == "Excluded"]; tt <- t.test(a, b)
  sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2))
  tibble(Measure = label, n_inc = length(a), M_inc = mean(a), SD_inc = sd(a),
         n_exc = length(b), M_exc = mean(b), SD_exc = sd(b), Diff_inc_minus_exc = mean(a) - mean(b),
         CI_low = tt$conf.int[1], CI_high = tt$conf.int[2], t = unname(tt$statistic),
         df = unname(tt$parameter), p = tt$p.value, d = (mean(a) - mean(b)) / sp)
}
first <- filter(data, pos_person == 1)
save_csv(bind_rows(
  welch_row((first$TS_MaF_RT - first$TS_MaSelf_RT) * 1000, first$Cyber_group, "Friend RT minus Self RT, first position"),
  welch_row(first$TS_MaSelf_RT * 1000, first$Cyber_group, "Self RT, first position"),
  welch_row(first$TS_MaF_RT * 1000, first$Cyber_group, "Friend RT, first position"),
  welch_row(first$TS_MaU_RT * 1000, first$Cyber_group, "Stranger RT, first position"),
  welch_row((data$TS_MaF_RT - data$TS_MaSelf_RT) * 1000, data$Cyber_group, "Friend RT minus Self RT, full sample")
), "05_robustness", "R2_person_task_first_position")
save_csv(count(data, Cyber_group, pos_person, name = "N"), "05_robustness", "R2_person_task_position_by_group")

# =============================================================================
# 8. Associations with post-task affect and loneliness: Person task (Results)
#    RT prioritisation ~ Cyber-group x Person x Predictor + (1 | participant)
#    Effect codes: Cyber-group Included -0.5 / Excluded +0.5; Person Friend -0.5 / Self +0.5
# =============================================================================
person_long <- data %>%
  select(ID, g, SPM1, FPM1, Positive_Affect_z, Negative_Affect_z, UCLA_total_c) %>%
  pivot_longer(c(SPM1, FPM1), names_to = "Score", values_to = "RT") %>%
  mutate(p = if_else(Score == "SPM1", 0.5, -0.5), ID = factor(ID))
predictors <- c("Negative Affect" = "Negative_Affect_z", "Positive Affect" = "Positive_Affect_z",
                "Total loneliness" = "UCLA_total_c")
person_models <- lapply(names(predictors), function(lab) {
  dd <- mutate(person_long, P = .data[[predictors[[lab]]]])
  fit <- lmer(RT ~ g * p * P + (1 | ID), data = dd)
  a <- as.data.frame(anova(fit, type = 3, ddf = "Satterthwaite"))
  cf <- as.data.frame(summary(fit)$coefficients)
  list(anova = tibble(Predictor = lab, Effect = rownames(a), df_num = a$NumDF, df_den = a$DenDF,
                      F = a[["F value"]], p = a[["Pr(>F)"]]),
       coef = tibble(Predictor = lab, Term = rownames(cf), b = cf$Estimate, SE = cf[["Std. Error"]],
                     df = cf$df, t = cf[["t value"]], p = cf[["Pr(>|t|)"]]))
})
person_anova <- bind_rows(lapply(person_models, `[[`, "anova"))
person_coef <- bind_rows(lapply(person_models, `[[`, "coef"))
three_way <- filter(person_coef, Term == "g:p:P") %>% mutate(p_BH = p.adjust(p, "BH"))
save_csv(person_anova, "06_post_task_measures", "person_models_anova")
save_csv(person_coef, "06_post_task_measures", "person_models_coefficients")
save_csv(three_way, "06_post_task_measures", "person_models_three_way_BH")
self_lon <- as.data.frame(summary(lm(SPM1 ~ g * UCLA_total_c, data = data))$coefficients)
save_csv(rownames_to_column(self_lon, "Term"), "06_post_task_measures", "self_prioritisation_loneliness")

# =============================================================================
# 9. Supplementary Tables S-1.1 and S-1.2: Emotion and Reward tasks
#    Outcome ~ Cyber-group (+ or x) Predictor; Cyber-group sum-coded (Included +1,
#    Excluded -1); BH within each model across all coefficients.
# =============================================================================
data <- data %>% mutate(
  Reward_RT_High_minus_Medium = HRPM1 - MRPM1,     # positive = larger high-reward prioritisation
  Emotion_RT_Happy_minus_Sad = HaPM1 - SaPM1,      # positive = larger happy prioritisation
  Emotion_ACC_Happy_minus_Sad = 100 * (Bias_ACC_Happy - Bias_ACC_Sad))
outcomes <- c("Reward_RT_High_minus_Medium", "Emotion_RT_Happy_minus_Sad", "Emotion_ACC_Happy_minus_Sad")
supp <- list()
for (o in outcomes) for (lab in names(predictors)) for (type in c("Adjusted", "Moderation")) {
  f <- as.formula(paste(o, if (type == "Adjusted") "~ Cyber_group + P" else "~ Cyber_group * P"))
  fit <- lm(f, data = mutate(data, P = .data[[predictors[[lab]]]]))
  cf <- as.data.frame(summary(fit)$coefficients)
  supp[[length(supp) + 1]] <- tibble(Outcome = o, Predictor = lab, Model = type, Term = rownames(cf),
                                     b = cf$Estimate, SE = cf[["Std. Error"]], t = cf[["t value"]],
                                     df = df.residual(fit), p = cf[["Pr(>|t|)"]]) %>%
    mutate(p_BH = p.adjust(p, "BH"))
}
save_csv(bind_rows(supp), "07_supplement", "tables_S1-1_S1-2_models")
reward_slopes <- data %>% group_by(Cyber_group) %>%
  summarise(n = n(), slope_ms_per_point = coef(lm(Reward_RT_High_minus_Medium ~ UCLA_total))[2],
            r = cor(Reward_RT_High_minus_Medium, UCLA_total),
            p = cor.test(Reward_RT_High_minus_Medium, UCLA_total)$p.value, .groups = "drop")
save_csv(reward_slopes, "07_supplement", "reward_loneliness_slopes_by_group")

# Box 4: between-group comparison of correlations (Fisher z)
fisher <- function(x, y, label) {
  r <- c(cor(x[data$Cyber_group == "Included"], y[data$Cyber_group == "Included"]),
         cor(x[data$Cyber_group == "Excluded"], y[data$Cyber_group == "Excluded"]))
  z <- (atanh(r[1]) - atanh(r[2])) / sqrt(1 / (n1 - 3) + 1 / (n2 - 3))
  tibble(Pair = label, r_included = r[1], r_excluded = r[2], z = z, p = 2 * pnorm(-abs(z)))
}
save_csv(bind_rows(fisher(data$HRPM1, data$UCLA_total, "High reward - Loneliness"),
                   fisher(data$HaPM1, data$Neg_PANAS, "Happy - negative PANAS")),
         "07_supplement", "box4_correlation_comparison")

# Table S1: accuracy by group, trial type and association (test trials)
acc_cols <- grep("^T[SVR]_M[ai].*_Acc$", names(data), value = TRUE)
tableS1 <- data %>% select(Cyber_group, all_of(acc_cols)) %>%
  pivot_longer(-Cyber_group, names_to = "Column", values_to = "Accuracy") %>%
  group_by(Cyber_group, Column) %>%
  summarise(Mean = mean(Accuracy), SE = sd(Accuracy) / sqrt(n()), .groups = "drop") %>%
  mutate(Task = dplyr::recode(substr(Column, 1, 2), TS = "Person", TV = "Emotion", TR = "Reward"),
         Trial = if_else(grepl("_Ma", Column), "Match", "Mismatch"),
         Association = dplyr::recode(sub("^T[SVR]_M[ai](.*)_Acc$", "\\1", Column),
                              Self = "Self", F = "Friend", U = "Stranger", H = "Happy", S = "Sad",
                              N = "Neutral", `2` = "High reward", `1` = "Medium reward",
                              `0` = "No reward"))
save_csv(tableS1, "07_supplement", "table_S1_accuracy")
tableS1_layout <- tableS1 %>%
  mutate(Cell = sprintf("%.2f (%.2f)", Mean, SE), Column_label = paste(Cyber_group, Trial)) %>%
  select(Task, Association, Column_label, Cell) %>%
  pivot_wider(names_from = Column_label, values_from = Cell) %>%
  select(Task, Association, `Included Match`, `Included Mismatch`, `Excluded Match`, `Excluded Mismatch`) %>%
  arrange(factor(Task, levels = c("Person", "Emotion", "Reward")),
          factor(Association, levels = c("Self", "Friend", "Stranger", "Happy", "Sad", "Neutral",
                                         "High reward", "Medium reward", "No reward")))
save_csv(tableS1_layout, "07_supplement", "table_S1_as_in_supplement")

# Table S3: task order by group
tableS3 <- task_order %>% count(order_str, group, name = "N") %>%
  pivot_wider(names_from = group, values_from = N, values_fill = 0) %>%
  mutate(Total = Included + Excluded)
save_csv(tableS3, "07_supplement", "table_S3_task_order_by_group")

# =============================================================================
# 10. Figures 2 and 3 (same design as in the manuscript)
# =============================================================================
fig_dir <- file.path(out_dir, "figures"); dir.create(fig_dir, showWarnings = FALSE)
desc_all <- bind_rows(lapply(task_res, `[[`, "descriptives")) %>%
  mutate(Task = factor(Task, levels = tasks$Task), Cyber_group = factor(Cyber_group, levels = c("Included", "Excluded")))

acc_plot_data <- desc_all %>% filter(Measure == "Accuracy") %>%
  mutate(BiasType = factor(paste(BiasType, "prioritisation"),
                           levels = c("Self prioritisation", "Friend prioritisation", "High reward prioritisation",
                                      "Medium reward prioritisation", "Happy prioritisation", "Sad prioritisation")))
figure2 <- ggplot(acc_plot_data, aes(Cyber_group, Mean, group = BiasType, shape = BiasType, linetype = BiasType)) +
  geom_hline(yintercept = 0, linewidth = 0.35, linetype = "dashed", color = "black") +
  geom_line(position = position_dodge(width = 0.35), linewidth = 0.65, color = "black") +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), position = position_dodge(width = 0.35),
                width = 0.12, linewidth = 0.55, color = "black") +
  geom_point(position = position_dodge(width = 0.35), size = 3.2, stroke = 0.9, color = "black", fill = "white") +
  facet_grid(. ~ Task, scales = "free_y") +
  scale_shape_manual(values = c("Self prioritisation" = 21, "Friend prioritisation" = 22,
                                "High reward prioritisation" = 23, "Medium reward prioritisation" = 24,
                                "Happy prioritisation" = 25, "Sad prioritisation" = 8)) +
  scale_linetype_manual(values = c("Self prioritisation" = "solid", "Friend prioritisation" = "dashed",
                                   "High reward prioritisation" = "solid", "Medium reward prioritisation" = "dashed",
                                   "Happy prioritisation" = "solid", "Sad prioritisation" = "dashed")) +
  labs(x = "Cyber Group", y = "Accuracy prioritisation effect (%)", shape = NULL, linetype = NULL) +
  theme_classic(base_size = 13) +
  theme(strip.background = element_rect(fill = "white", color = "black", linewidth = 0.45),
        strip.text = element_text(size = 13, face = "bold"),
        axis.text.x = element_text(size = 12), axis.text.y = element_text(size = 11),
        axis.title.x = element_text(size = 13, margin = margin(t = 8)),
        axis.title.y = element_text(size = 13, margin = margin(r = 8)),
        legend.position = "top", legend.text = element_text(size = 11),
        legend.key.width = unit(1.2, "cm"),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.45),
        panel.spacing.x = unit(1.2, "lines"),
        axis.line = element_line(linewidth = 0.45), axis.ticks = element_line(linewidth = 0.45))

rt_plot_data <- desc_all %>% filter(Measure == "RT") %>%
  mutate(BiasType = factor(BiasType, levels = c("Self", "Friend", "High reward", "Medium reward", "Happy", "Sad")))
figure3 <- ggplot(rt_plot_data, aes(Cyber_group, Mean, group = BiasType, shape = BiasType, linetype = BiasType)) +
  geom_hline(yintercept = 0, linewidth = 0.35, linetype = "dashed", color = "grey45") +
  geom_line(position = position_dodge(width = 0.20), linewidth = 0.70, color = "black") +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), position = position_dodge(width = 0.20),
                width = 0.08, linewidth = 0.70, color = "black") +
  geom_point(position = position_dodge(width = 0.20), size = 3.4, stroke = 1.0, color = "black", fill = "white") +
  facet_wrap(~ Task, nrow = 1) +
  scale_shape_manual(values = c("Self" = 21, "Friend" = 24, "High reward" = 22, "Medium reward" = 23,
                                "Happy" = 25, "Sad" = 8)) +
  scale_linetype_manual(values = c("Self" = "solid", "Friend" = "dashed", "High reward" = "dotdash",
                                   "Medium reward" = "longdash", "Happy" = "twodash", "Sad" = "dotted")) +
  labs(x = "Cyber Group", y = "RT prioritisation effect (ms)", shape = NULL, linetype = NULL) +
  guides(shape = guide_legend(nrow = 2, byrow = TRUE), linetype = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_classic(base_size = 13) +
  theme(strip.background = element_blank(), strip.text = element_text(size = 14, face = "bold"),
        axis.title.x = element_text(size = 13, margin = margin(t = 8)),
        axis.title.y = element_text(size = 13, margin = margin(r = 8)),
        axis.text.x = element_text(size = 12), axis.text.y = element_text(size = 12),
        legend.position = "top", legend.title = element_blank(), legend.text = element_text(size = 11),
        legend.key.width = unit(1.4, "cm"), panel.spacing = unit(1.2, "lines"),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.45),
        axis.line = element_line(linewidth = 0.45), axis.ticks = element_line(linewidth = 0.45))

ggsave(file.path(fig_dir, "Figure2_accuracy_prioritisation.png"), figure2, width = 10, height = 5.24, dpi = 600)
ggsave(file.path(fig_dir, "Figure2_accuracy_prioritisation.pdf"), figure2, width = 10, height = 5.24)
ggsave(file.path(fig_dir, "Figure3_RT_prioritisation.png"), figure3, width = 10, height = 5, dpi = 600)
ggsave(file.path(fig_dir, "Figure3_RT_prioritisation.pdf"), figure3, width = 10, height = 5)


# =============================================================================
# 11. Supplementary Box 2 and Box 3 (Figure S1)
# =============================================================================
# Box 2a: distributions of RT prioritisation effects in match trials
box2_long <- data %>%
  select(ID, Self = SPM1, Friend = FPM1, `High reward` = HRPM1, `Medium reward` = MRPM1,
         Happy = HaPM1, Sad = SaPM1) %>%
  pivot_longer(-ID, names_to = "Association", values_to = "Prioritisation") %>%
  mutate(Association = factor(Association, levels = c("Self", "Happy", "High reward", "Friend",
                                                      "Medium reward", "Sad")))
box2_summary <- ci_summary(box2_long, "Prioritisation", "Association")
save_csv(box2_summary, "07_supplement", "box2_prioritisation_match_descriptives")
box2a <- ggplot(box2_long, aes(Association, Prioritisation)) +
  geom_hline(yintercept = 0, linewidth = 0.35, linetype = "dotted") +
  geom_jitter(width = 0.18, height = 0, size = 1.4, alpha = 0.7) +
  geom_errorbar(data = box2_summary, aes(y = Mean, ymin = CI_low, ymax = CI_high),
                width = 0, linewidth = 2.2, colour = "#C51B7D") +
  geom_line(data = box2_summary, aes(y = Mean, group = 1), colour = "#E7298A", linewidth = 0.5) +
  labs(x = NULL, y = "RT prioritisation effect (ms)") +
  theme_bw(base_size = 13) + theme(panel.grid.minor = element_blank())
ggsave(file.path(fig_dir, "Box2a_prioritisation_distributions.png"), box2a, width = 10, height = 5.6, dpi = 600)

# Box 2b: mean RT per condition (test trials), match and mismatch, by group
rt_cols <- grep("^T[SVR]_M[ai].*_RT$", names(data), value = TRUE)
box2b_data <- data %>% select(Cyber_group, all_of(rt_cols)) %>%
  pivot_longer(-Cyber_group, names_to = "Column", values_to = "RT") %>%
  mutate(RT = RT * 1000,
         Task = factor(dplyr::recode(substr(Column, 1, 2), TS = "Personal task", TV = "Valence task",
                                     TR = "Reward task"),
                       levels = c("Personal task", "Valence task", "Reward task")),
         Trial = if_else(grepl("_Ma", Column), "Match", "Mismatch"),
         Condition = dplyr::recode(sub("^T[SVR]_M[ai](.*)_RT$", "\\1", Column),
                                   Self = "Self", F = "Friend", U = "Unknown", H = "Happy", S = "Sad",
                                   N = "Neutral", `2` = "High reward", `1` = "Medium reward",
                                   `0` = "No reward"),
         Condition = factor(Condition, levels = c("Self", "Friend", "Unknown", "Happy", "Sad", "Neutral",
                                                  "High reward", "Medium reward", "No reward")))
box2b_summary <- ci_summary(box2b_data, "RT", c("Cyber_group", "Task", "Trial", "Condition"))
save_csv(box2b_summary, "07_supplement", "box2_mean_RT_by_condition")
box2b <- ggplot(box2b_summary, aes(Condition, Mean, colour = Trial, group = Trial)) +
  geom_line(linewidth = 0.8) +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.1, linewidth = 0.5) +
  geom_point(size = 2.6, shape = 21, fill = "white", stroke = 1.2) +
  facet_grid(Cyber_group ~ Task, scales = "free_x") +
  scale_colour_manual(values = c(Match = "#1B4F72", Mismatch = "#E67E22")) +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x)) +
  labs(x = NULL, y = "Response time (ms)", colour = NULL) +
  theme_classic(base_size = 13) +
  theme(legend.position = "top", strip.background = element_blank(),
        strip.text = element_text(face = "bold"),
        panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.45))
ggsave(file.path(fig_dir, "Box2b_mean_RT_by_condition.png"), box2b, width = 10, height = 6.5, dpi = 600)

# Box 3, Figure S1: prioritisation in mismatch trials (shape category),
# one-sample t-tests against zero and Bayes factors (default Cauchy prior, r = 0.707)
mismatch_cols <- c(Self = "SPMM1", Friend = "FPMM1", `High reward` = "HRPMM1",
                   `Medium reward` = "MRPMM1", Happy = "HaPMM1", Sad = "SaPMM1")
figS1_stats <- bind_rows(lapply(names(mismatch_cols), function(lab) {
  bind_rows(lapply(levels(data$Cyber_group), function(grp) {
    x <- data[[mismatch_cols[[lab]]]][data$Cyber_group == grp]
    tt <- t.test(x)
    tibble(Association = lab, Cyber_group = grp, N = length(x), Mean = mean(x),
           CI_low = tt$conf.int[1], CI_high = tt$conf.int[2], t = unname(tt$statistic),
           df = unname(tt$parameter), p = tt$p.value, Cohens_d = mean(x) / sd(x),
           BF10 = extractBF(ttestBF(x))$bf)
  }))
})) %>% mutate(Association = factor(Association, levels = names(mismatch_cols)),
               Cyber_group = factor(Cyber_group, levels = c("Included", "Excluded")),
               Stars = case_when(p < .001 ~ "***", p < .01 ~ "**", p < .05 ~ "*", TRUE ~ ""))
save_csv(figS1_stats, "07_supplement", "figure_S1_mismatch_one_sample_tests")
figS1 <- ggplot(figS1_stats, aes(Association, Mean, fill = Cyber_group)) +
  geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_col(position = position_dodge(0.8), width = 0.7, colour = "black", linewidth = 0.3) +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), position = position_dodge(0.8), width = 0.12) +
  geom_text(aes(label = Stars, y = if_else(Mean >= 0, CI_high + 6, CI_low - 14)),
            position = position_dodge(0.8), size = 5) +
  scale_fill_manual(values = c(Included = "#F4A582", Excluded = "#762A83")) +
  labs(x = NULL, y = "Prioritisation effect (ms)", fill = NULL) +
  theme_classic(base_size = 13) + theme(legend.position = "top")
fmt_p <- function(p) if (p < .001) "p<.001" else paste0("p=", sub("^0", "", sprintf("%.3f", p)))
fmt_bf <- function(bf) if (bf > 100) "BF10 > 100" else if (bf < 1) "BF10 < 1" else sprintf("BF10 = %.2f", bf)
figS1_cells <- figS1_stats %>%
  mutate(Cell = paste0(sprintf("t=%.2f, ", t), sapply(p, fmt_p),
                       if_else(p < .05, sprintf("\nCohen's d = %.2f", Cohens_d), ""),
                       "\n", sapply(BF10, fmt_bf))) %>%
  select(Cyber_group, Association, Cell) %>%
  pivot_wider(names_from = Association, values_from = Cell)
figS1_table <- as.data.frame(figS1_cells[, -1], check.names = FALSE)
rownames(figS1_table) <- as.character(figS1_cells$Cyber_group)
table_grob <- tableGrob(figS1_table, theme = ttheme_minimal(base_size = 11,
                        core = list(fg_params = list(hjust = 0.5)),
                        colhead = list(fg_params = list(fontface = "bold")),
                        rowhead = list(fg_params = list(fontface = "bold"))))
figS1_full <- arrangeGrob(figS1, table_grob, ncol = 1, heights = c(2.2, 1))
ggsave(file.path(fig_dir, "FigureS1_mismatch_prioritisation.png"), figS1_full, width = 8.5, height = 6.8, dpi = 600)

writeLines(capture.output(sessionInfo()), file.path(out_dir, "session_info.txt"))
message("Done. All results are in: ", normalizePath(out_dir))
