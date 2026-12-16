The Isolated Self - analysis for the round-2 revision
====================================================

HOW TO RUN
----------
1. Keep these three files together in this folder:
     Data_analysis_R2.R
     Self_Prior_data_cleaned.xlsx      (sheet "Self_Prior_data_cleaned", 113 participants)
     task_order_by_participant.csv     (task order for each participant)
2. Open Data_analysis_R2.R in RStudio and click "Source"
   (or, in a terminal opened in this folder: Rscript Data_analysis_R2.R).
3. The script uses no file paths. It finds its own folder, reads the two data
   files from it and writes everything to the subfolder "results".
   It runs from start to end in about 10 seconds.

R packages: readxl, dplyr, tidyr, tibble, afex, emmeans, effectsize, lmerTest,
car, ggplot2, BayesFactor, gridExtra. The versions used for the verification run are listed in
results/session_info.txt.

CHANGES COMPARED WITH Data_analysis.Rmd
---------------------------------------
1. Reward accuracy prioritisation is computed as in the Person and Emotion
   tasks: match accuracy for high (code 2) or medium (code 1)
   reward minus match accuracy for no reward (code 0). In the workbook
   columns Bias_ACC_R_High / Bias_ACC_R_Med the two levels were swapped and the
   no-reward mismatch trials were used as baseline.
2. PANAS scores are taken from Pos_PANAS and Neg_PANAS, which are the values
   in Table 1 and in the manuscript models. (The columns "Positive Affect
   Score" / "Negative Affect Score" are shifted by one row for participants
   34-45 and are not used.)
3. Loneliness is the total score of the three UCLA items (range 3-9),
   mean-centred in the models. The single items are no longer analysed.
4. Accuracy outcomes in the predictor models use the accuracy prioritisation
   scores (Bias_ACC_*), not SPM/FPM/HaPM/SaPM, which hold RT in seconds.
5. Round-2 analyses added: internal consistency of the loneliness scale,
   participants who completed the Person task first, Table S1 accuracy.

WHERE EACH REPORTED RESULT COMES FROM (folder results/)
-------------------------------------------------------
Methods
  A priori sample size (36 participants)           01_methods/a_priori_sample_size.csv
  Sensitivity analysis (d = 0.53, f = 0.27)        01_methods/sensitivity_analysis.csv
  Loneliness scale, alpha = .59                    01_methods/ucla_internal_consistency.csv
  Overall accuracy per task (.90, .90, .86)        01_methods/overall_task_accuracy.csv
Results
  Table 1 (age, PANAS, loneliness, sex; t-tests)   02_table1/
  Cyberball manipulation checks                    03_manipulation/
  Accuracy and RT ANOVAs (F, p, p_BH, eta_p^2)     04_task_anovas/task_anova.csv
  Follow-up contrasts, mean differences, CIs       04_task_anovas/task_contrasts.csv
  Cohen's d / d_z                                  04_task_anovas/task_effects.csv
  Estimated marginal means (e.g. 81.70, 6.41 ms)   04_task_anovas/task_marginal.csv
  Means and 95% CIs plotted in Figures 2 and 3     04_task_anovas/task_descriptives.csv
  Friend over Stranger, t(57) = 5.40, t(54) = 4.08 04_task_anovas/friend_vs_stranger_one_sample.csv
  Welch, permutation, bootstrap, leave-one-out     05_robustness/personal_RT_interaction_robustness.csv
  Cross-domain comparison (GG, Holm)               05_robustness/cross_domain_anova.csv, cross_domain_contrasts.csv
  Person task completed first (Reviewer 2, C1)     05_robustness/R2_person_task_first_position.csv
  Person-task position by group                    05_robustness/R2_person_task_position_by_group.csv
  Affect and loneliness models (F, b, SE, t, p)    06_post_task_measures/person_models_anova.csv, person_models_coefficients.csv
    (terms: g = Cyber-group, p = Person, P = predictor;
     coding Included -0.5 / Excluded +0.5, Friend -0.5 / Self +0.5)
  Three-way interactions with BH (p_BH)            06_post_task_measures/person_models_three_way_BH.csv
  Self-prioritisation and loneliness               06_post_task_measures/self_prioritisation_loneliness.csv
Figures
  Figure 2 (accuracy)                              figures/Figure2_accuracy_prioritisation.png / .pdf
  Figure 3 (RT)                                    figures/Figure3_RT_prioritisation.png / .pdf
Supplementary Materials
  Table S1 (accuracy by group, trial, association) 07_supplement/table_S1_as_in_supplement.csv
                                                   (long format: table_S1_accuracy.csv)
  Table S3 (task order by group)                   07_supplement/table_S3_task_order_by_group.csv
  Tables S-1.1 and S-1.2                           07_supplement/tables_S1-1_S1-2_models.csv
    (Cyber_group1 = Cyber-group, sum-coded Included +1 / Excluded -1;
     P = predictor; BH within each model)
  Reward slopes and correlations by group          07_supplement/reward_loneliness_slopes_by_group.csv
  Box 4 (Fisher z)                                 07_supplement/box4_correlation_comparison.csv
  Box 2, distributions of match prioritisation     figures/Box2a_prioritisation_distributions.png,
                                                   07_supplement/box2_prioritisation_match_descriptives.csv
  Box 2, mean RT per condition                     figures/Box2b_mean_RT_by_condition.png,
                                                   07_supplement/box2_mean_RT_by_condition.csv
  Box 3, Figure S1 (mismatch, shape category):     figures/FigureS1_mismatch_prioritisation.png
    one-sample t-tests, Cohen's d, BF10              (bars with 95% CIs and the statistics table),
                                                   07_supplement/figure_S1_mismatch_one_sample_tests.csv

