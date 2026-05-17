# =============================================================================
# NHANES 2023-2024 (Cycle L) — A1C Racial Inequality Analysis
# =============================================================================
# Author:  Portfolio Project
# Data:    CDC NHANES 2023-2024 public use files
# Purpose: Import A1C lab data, clean missing values, and analyse glycemic
#          control disparities across racial/ethnic groups
# Files:   GHB_L.XPT  — Glycohemoglobin (A1C)
#          DEMO_L.XPT — Demographics (race, age, income, sex, weights)
#          DIQ_L.XPT  — Diabetes questionnaire (diagnosis status)
# =============================================================================


# ── 0. INSTALL & LOAD PACKAGES ───────────────────────────────────────────────

packages <- c(
  "haven",       # read NHANES XPT files — preserves NA correctly
  "dplyr",       # data wrangling
  "tidyr",       # reshaping
  "ggplot2",     # visualisation
  "forcats",     # factor handling
  "scales",      # axis formatting
  "survey",      # complex survey weighted statistics
  "broom",       # tidy model output
  "writexl",     # export to Excel
  "naniar",      # missing data diagnostics
  "patchwork",   # combine ggplot panels
  "ggplot2"  # statistical annotation on plots (optional)


installed <- rownames(installed.packages())
to_install <- packages[!packages %in% installed]
if (length(to_install) > 0) install.packages(to_install))

lapply(packages, library, character.only = TRUE)


# ── 1. DOWNLOAD NHANES FILES  ─────────────────────────────────────────────────
# Uncomment and run this block once to download directly from CDC

# base_url <- https://wwwn.cdc.gov/Nchs/Nhanes/2023-"2024/"
# dir.create("nhanes_data", showWarnings = FALSE)
#
# files <- c("GHB_L.XPT", "DEMO_L.XPT", "DIQ_L.XPT")# download the files that 
#contain data on A1C, demographics and race
# for (f in files) {
#   download.file(
#     url      = paste0(base_url, f),
#     destfile = file.path("nhanes_data", f),
#     mode     = "wb"   # binary mode essential for XPT files
#   )
#   cat("Downloaded:", f, "\n")
# }


# ── 2. IMPORT RAW DATA ────────────────────────────────────────────────────────

cat("\n=== NHANES 2023-2024 A1C RACIAL INEQUALITY ANALYSIS ===\n\n")
cat("Step 1: Importing XPT files...\n")

# Set path to folder containing downloaded XPT files
data_path1 <- "C:/Users/Owner/Downloads/GHB_L (2).xpt"# ← change if needed
data_path2<- "C:/Users/Owner/Downloads/DEMO_L.xpt"
data_path3 <- "C:/Users/Owner/Downloads/DIQ_L.xpt"

ghb  <- haven::read_xpt("C:/Users/Owner/Downloads/GHB_L (2).xpt", c("SEQN","LBXGH"))   # A1C lab
head(ghb)
tail(ghb)
demo <- haven::read_xpt("C:/Users/Owner/Downloads/DEMO_L.xpt", c("SEQN",
                                                                 "RIAGENDR",
                                                                 "RIDAGEYR",
                                                                 "RIDRETH1",
                                                                 "RIDRETH3",
                                                                 "DMDMARTZ",
                                                                 "INDFMPIR",
                                                                 "WTMEC2YR",
                                                                 "SDMVSTRA",
                                                                 "WTINT2YR",
                                                                 "SDMVPSU")
                        )  # demographics
demo

diq  <- haven::read_xpt("C:/Users/Owner/Downloads/DIQ_L.xpt", c("SEQN", "DIQ010", "DIQ050")) # diabetes Qx
diq

cat("  GHB_L  rows:", nrow(ghb),  "| cols:", ncol(ghb),  "\n")
cat("  DEMO_L rows:", nrow(demo), "| cols:", ncol(demo), "\n")
cat("  DIQ_L  rows:", nrow(diq),  "| cols:", ncol(diq),  "\n")


# Merge: left join keeps all demo records, adds lab/Qx where available
df_raw <- demo |>
  left_join(ghb, by = "SEQN") |>
  left_join(diq, by = "SEQN")

cat("  Raw merged rows:", nrow(df_raw), "\n")
df_raw
#Initial wrangling of the data
# Adults 18+ only (Type 2 DM is primarily an adult condition)
n_raw <- nrow(df_raw)
df_adults <- df_raw |> filter(RIDAGEYR >= 18)
n_adults  <- nrow(df_adults)

cat("  After age ≥18 filter:", n_adults,
    "| Removed:", n_raw - n_adults, "\n")


# ── 4. MISSING A1C — DIAGNOSE BEFORE CLEANING ─────────────────────────────────

cat("\nStep 3: Diagnosing missing A1C values...\n")

# 4a. Check for zero values (Excel import trap — should be 0 in R)
n_zeros <- sum(df_adults$LBXGH == 0, na.rm = TRUE)
cat("  Zero A1C values (should be 0 from haven import):", n_zeros, "\n")

# 4b. Overall missing count
n_miss <- sum(is.na(df_adults$LBXGH))
cat("  Missing A1C (NA):", n_miss, "(", round(n_miss / n_adults * 100, 1), "%)\n")

# 4c. Is missingness uniform across racial groups?
cat("\n  Missing A1C by racial group:\n")
miss_by_race <- df_adults |>
  group_by(RIDRETH3) |>
  summarise(
    n          = n(),
    n_miss     = sum(is.na(LBXGH)),
    pct_miss   = round(mean(is.na(LBXGH)) * 100, 1),
    .groups    = "drop"
  )
print(miss_by_race)

# 4d. Range check — physiologically implausible values
cat("\n  A1C range among non-missing values:\n")
df_adults |>
  filter(!is.na(LBXGH)) |>
  summarise(
    min_a1c    = min(LBXGH),
    max_a1c    = max(LBXGH),
    n_below_3  = sum(LBXGH < 3.0),
    n_above_20 = sum(LBXGH > 20.0)
  ) |>
  print()


# ── 5. CLEAN & LABEL ──────────────────────────────────────────────────────────


  cat("\nStep 4: Cleaning and labelling variables...\n")

# 5a. Race/ethnicity lookup
race_map <- c(
  "3" = "Non-Hispanic White",
  "1"= "Hispanic American",
  "2" = "Other Hispanic",
  "4" = "Non-Hispanic Black",
  "6" = "Non-Hispanic Asian",
  "7" = "Other/Multiracial"
)

    df_clean <- df_adults |>
  mutate(
    # ── Fix zeros (safety net even though haven handles NAs)
    LBXGH = if_else(LBXGH == 0, NA_real_, LBXGH),
    
    # ── Flag implausible values before removing
    a1c_flag = case_when(
      is.na(LBXGH) & WTMEC2YR == 0 ~ "no_exam_weight",
      is.na(LBXGH)                  ~ "lab_not_collected",
      LBXGH < 3.0                   ~ "below_range",
      LBXGH > 20.0                  ~ "above_range",
      TRUE                          ~ "valid"
    ),
    
    # ── Remove implausible values
    LBXGH = if_else(a1c_flag %in% c("below_range", "above_range"),
                    NA_real_, LBXGH),
    
    # ── A1C clinical category (ADA thresholds)
    a1c_category = case_when(
      is.na(LBXGH)                          ~ NA_character_,
      LBXGH < 5.7                           ~ "Normal",
      LBXGH >= 5.7  & LBXGH < 6.5          ~ "Prediabetes",
      LBXGH >= 6.5  & LBXGH <= 8.0         ~ "Diabetes",
      LBXGH > 8.0                           ~ "Poorly controlled"
    ),
    a1c_category = factor(a1c_category,
                          levels = c("Normal", "Prediabetes",
                                     "Diabetes", "Poorly controlled")),
    
    # ── Race label
    race_label = race_map[as.character(RIDRETH3)],
    race_label = factor(race_label, levels = unname(race_map)),
    
    # ── Sex label
    sex_label = if_else(RIAGENDR == 1, "Male", "Female"),
    
    # ── Diabetes diagnosis (recode refused/unknown to NA)
    diagnosed_dm = case_when(
      DIQ010 == 1            ~ "Diagnosed",
      DIQ010 == 2            ~ "Not diagnosed",
      DIQ010 %in% c(7, 9)   ~ NA_character_,
      TRUE                   ~ NA_character_
    ),
    
    # ── Income quartile (exclude missing/zero income)
    income_valid = if_else(INDFMPIR > 0 & !is.na(INDFMPIR),
                           INDFMPIR, NA_real_),
    income_quartile = {
      q <- ntile(income_valid, 4)
      factor(q, labels = c("Q1 Low", "Q2", "Q3", "Q4 High"))
    },
    
    # ── Undiagnosed diabetic flag (A1C ≥ 6.5 but told no DM)
    undiagnosed_dm = case_when(
      LBXGH >= 6.5 & diagnosed_dm == "Not diagnosed" ~ "Undiagnosed",
      LBXGH >= 6.5 & diagnosed_dm == "Diagnosed"     ~ "Diagnosed",
      TRUE                                             ~ NA_character_
    )
  )
df_clean

# Exclusion log — keep for audit trail / flow diagram
exclusion_log <- df_clean |>
  filter(a1c_flag != "valid") |>
  count(a1c_flag, name = "excluded_n") |>
  mutate(pct = round(excluded_n / n_adults * 100, 1))
cat("\n  Exclusion summary:\n")
print(exclusion_log)

# Final analytic dataset
df_analytic <- df_clean |>
  filter(a1c_flag == "valid", !is.na(race_label))

cat("\n  Final analytic N:", nrow(df_analytic), "\n")
df_analytic


# ── 6. SURVEY DESIGN OBJECT ───────────────────────────────────────────────────
# CRITICAL: Applies NHANES complex survey weights for nationally representative
# estimates. Without this, results are NOT generalizable to the US population.

cat("\nStep 5: Setting up survey design object...\n")

svy_design <- svydesign(
  id      = ~SDMVPSU,    # primary sampling units
  strata  = ~SDMVSTRA,   # strata
  weights = ~WTMEC2YR,   # MEC exam weight (required for lab data)
  nest    = TRUE,
  data    = df_analytic
)

cat("  Survey design object created.\n")
cat("  Strata:", length(unique(df_analytic$SDMVSTRA)), "\n")
cat("  PSUs:  ", length(unique(df_analytic$SDMVPSU)),  "\n")


# ── 7. DESCRIPTIVE STATISTICS — UNWEIGHTED & WEIGHTED ────────────────────────

cat("\nStep 6: Computing descriptive statistics...\n")

# 7a. Unweighted sample N by race
n_by_race <- df_analytic |>
  count(race_label, a1c_category) |>
  tidyr::pivot_wider(names_from = a1c_category, values_from = n,
                     values_fill = 0)

cat("\n  Unweighted N by race × A1C category:\n")
print(n_by_race)

# 7b. Weighted mean A1C by race
cat("\n  Weighted mean A1C by race (nationally representative):\n")
mean_a1c_race <- svyby(
  formula = ~LBXGH,
  by      = ~race_label,
  design  = svy_design,
  FUN     = svymean,
  na.rm   = TRUE
) |>
  as.data.frame() |>
  rename(mean_a1c = LBXGH, se = sd(LBXGH) |>
  mutate(
    ci_lower = mean_a1c - 1.96 * se,
    ci_upper = mean_a1c + 1.96 * se,
    across(where(is.numeric), ~ round(.x, 2))
  ),
print(mean_a1c_race)

# 7c. Weighted prevalence of poor control (A1C > 8%) by race
cat("\n  Weighted % with poorly controlled DM (A1C > 8%) by race:\n")
df_diabetic <- df_analytic |> filter(LBXGH >= 6.5)
svy_dm <- svydesign(
  id = ~SDMVPSU, strata = ~SDMVSTRA,
  weights = ~WTMEC2YR, nest = TRUE, data = df_diabetic
)
poor_ctrl <- svyby(
  formula = ~I(LBXGH > 8.0),
  by      = ~race_label,
  design  = svy_dm,
  FUN     = svymean,
  na.rm   = TRUE
) |>
  as.data.frame() |>
  rename(pct_poor_ctrl = `I(LBXGH > 8)TRUE`,
         se            = `se.I(LBXGH > 8)TRUE`) |>
  mutate(
    pct_poor_ctrl = round(pct_poor_ctrl * 100, 1),
    se            = round(se * 100, 2)
  )
print(poor_ctrl)

# 7d. Undiagnosed diabetes by race
cat("\n  Undiagnosed DM rate by race (among those with A1C ≥ 6.5):\n")
undiag <- df_analytic |>
  filter(!is.na(undiagnosed_dm), !is.na(race_label)) |>
  group_by(race_label) |>
  summarise(
    n_diabetic   = n(),
    n_undiag     = sum(undiagnosed_dm == "Undiagnosed", na.rm = TRUE),
    pct_undiag   = round(n_undiag / n_diabetic * 100, 1),
    .groups = "drop"
  ) |>
  filter(n_diabetic >= 30)  # suppress small cells per NCHS guidance
print(undiag)


# ── 8. STATISTICAL TESTING ────────────────────────────────────────────────────

cat("\nStep 7: Statistical testing...\n")

# 8a. Survey-weighted ANOVA — does mean A1C differ by race?
cat("\n  Survey-weighted F-test: mean A1C ~ race\n")
svyanova_result <- svyglm(
  LBXGH ~ race_label,
  design = svy_design
)
anova_tbl <- broom::tidy(svyanova_result)
print(anova_tbl)

# 8b. Pairwise comparisons: each race vs Non-Hispanic White (reference)
cat("\n  Pairwise A1C difference vs Non-Hispanic White:\n")
df_analytic2 <- df_analytic |>
  mutate(race_label = relevel(race_label, ref = "Non-Hispanic White"))
svy2 <- svydesign(
  id = ~SDMVPSU, strata = ~SDMVSTRA,
  weights = ~WTMEC2YR, nest = TRUE, data = df_analytic2
)
model_pairwise <- svyglm(LBXGH ~ race_label, design = svy2)
pairwise_tbl <- broom::tidy(model_pairwise, conf.int = TRUE) |>
  filter(term != "(Intercept)") |>
  mutate(
    term      = gsub("race_label", "", term),
    estimate  = round(estimate, 3),
    std.error = round(std.error, 3),
    p.value   = round(p.value, 4),
    conf.low  = round(conf.low, 3),
    conf.high = round(conf.high, 3),
    sig       = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      TRUE            ~ "ns"
    )
  )
cat("\n  (Positive estimate = higher A1C than Non-Hispanic White)\n")
print(pairwise_tbl)

# 8c. Multiple regression — does race effect persist after controlling
#     for income, age, sex, and education?
cat("\n  Adjusted regression: A1C ~ race + income + age + sex\n")
model_adjusted <- svyglm(
  LBXGH ~ race_label + income_valid + RIDAGEYR + sex_label,
  design = svy_design
)
adj_tbl <- broom::tidy(model_adjusted, conf.int = TRUE) |>
  mutate(across(where(is.numeric), ~ round(.x, 3))) |>
  mutate(sig = case_when(
    p.value < 0.001 ~ "***",
    p.value < 0.01  ~ "**",
    p.value < 0.05  ~ "*",
    TRUE            ~ "ns"
  ))
cat("\n  Race coefficients in adjusted model:\n")
print(adj_tbl)


