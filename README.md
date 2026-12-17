# The Isolated Self: data and analysis code

Data and R code for the manuscript "The Isolated Self: How Brief Social Exclusion Disrupts Self-Prioritization but Not Reward and Emotion Prioritization".

## Files

| File | Content |
|---|---|
| `Data_analysis.R` | Complete analysis: reproduces all statistics, tables and figures reported in the manuscript and the Supplementary Materials |
| `Self_Prior_data_cleaned.xlsx` | Participant-level data (sheet `Self_Prior_data_cleaned`, N = 113) |
| `task_order_by_participant.csv` | Task order for each participant |
| `README_R2.md` | Changes to the analyses, tables and figures since the initial submission |
| `results/` | Output of `Data_analysis.R` (tables as CSV, figures as PNG/PDF, R session information) |

## How to run

1. Download or clone the repository and keep the three files above in the same folder.
2. Open `Data_analysis.R` in RStudio and click **Source**, or run `Rscript Data_analysis.R` from this folder.
3. The script uses no file paths. It reads the data from its own folder and writes all output to `results/`. It runs in about 10 seconds.

R packages: readxl, dplyr, tidyr, tibble, afex, emmeans, effectsize, lmerTest, car, ggplot2, BayesFactor, gridExtra. The versions used are listed in `results/session_info.txt`. The bootstrap and permutation tests use fixed seeds, so all results are reproduced exactly.

## Variables

- `Cyber`: 1 = inclusion, 2 = exclusion.
- Test-trial columns: `TS_` Person task (Self, F = Friend, U = Stranger), `TR_` Reward task (0 = no reward, 1 = medium reward, 2 = high reward), `TV_` Emotion task (H = Happy, S = Sad, N = Neutral); `Ma` = match, `Mi` = mismatch; `_Acc` = proportion correct, `_RT` = mean RT of correct responses (s). Columns beginning with `P` are practice trials.
- RT prioritisation (ms): baseline association minus target association (e.g. `SPM1` = Stranger − Self).
- Accuracy prioritisation (percentage points): target minus baseline match accuracy. Reward accuracy prioritisation is computed in the script from `TR_Ma*_Acc`.
- Questionnaires: `Pos_PANAS`, `Neg_PANAS` (PANAS), `Rel_UCLA`, `Soc_UCLA`, `Isol_UCLA` (UCLA-3 items; the total score is analysed), `perc_toss`, `2a`, `2b` (Cyberball manipulation checks).
- Columns not used in the analyses: `Positive Affect Score`, `Negative Affect Score`, `Bias_ACC_R_High`, `Bias_ACC_R_Med`.

## Where each result comes from (`results/`)

| Result | File |
|---|---|
| A priori sample size, sensitivity analysis, Cronbach's α, overall task accuracy | `01_methods/` |
| Table 1 | `02_table1/` |
| Cyberball manipulation checks | `03_manipulation/` |
| Accuracy and RT ANOVAs, contrasts, effect sizes, marginal means | `04_task_anovas/` |
| Robustness tests, cross-task comparison, Person task completed first | `05_robustness/` |
| Post-task affect and loneliness models | `06_post_task_measures/` |
| Supplementary Tables S1, S3, S-1.1, S-1.2, Boxes 2–4, Figure S1 | `07_supplement/` |
| Figures 2 and 3, supplementary figures | `figures/` |

Not produced by this script: trial-level pre-processing (removal of responses < 200 ms) and the supplementary analyses based on label category (Box 1, Figure S2), which require the trial-level data.
