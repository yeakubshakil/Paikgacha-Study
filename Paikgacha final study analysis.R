############################################################

# Study: Saline vs Non-saline exposure and health outcomes
# Focus: Maternal health (MAOI + secondary outcomes) with IPTW
# 
# STATISTICAL TEST: HYBRID APPROACH
# - Fisher's Exact Test: 2×2 and small categorical (2-3 levels)
# - Chi-Square Test: Multi-category variables (4+ levels)
#
# INPUT:
#   - paikgacha_all_final_coded.xlsx   (recommended; already coded)
#
# OUTPUTS (created in ./outputs):
#   - missingness_summary.xlsx
#   - Table1_Sociodemographic.docx
#   - Table2_CV_Hydration.docx
#   - Table3_Dermatological.docx
#   - Table4_Maternal.docx
#   - Table5_GI.docx
#   - Table6_Mental_Psychosocial.docx
#   - Table7_Maternal_ORs.xlsx + Table7_Maternal_ORs.docx
#   - Figure2_Cardiovascular_Effects.png (2x2 multipanel)
#   - Figure3_Dermatological_Outcomes.png (2x2 multipanel)
#   - Figure4_Maternal_Forest.png (forest plot; adjusted ORs)
############################################################

# ----------------------------
# 0) Install & load packages
# ----------------------------
pkgs <- c(
  "readxl","dplyr","tidyr","stringr","forcats",
  "gtsummary","broom","ggplot2","scales","patchwork",
  "writexl","officer","flextable",
  "WeightIt"
)
to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if(length(to_install) > 0) install.packages(to_install)

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)

library(gtsummary)
library(broom)
library(ggplot2)
library(scales)
library(patchwork)

library(writexl)
library(officer)
library(flextable)

library(WeightIt)

# ----------------------------
# 0b) Paths
# ----------------------------
dir.create("outputs", showWarnings = FALSE)
DATA_PATH <- "paikgacha_all_final_coded.xlsx"

# ----------------------------
# 1) Load data
# ----------------------------
df_raw <- read_excel(DATA_PATH)
cat("Rows:", nrow(df_raw), "Cols:", ncol(df_raw), "\n")

# ----------------------------
# 2) Harmonize salinity & recode to labeled factors
# ----------------------------
df <- df_raw %>%
  mutate(
    Salinity = ifelse(is.na(Salinity), 2, Salinity),
    Salinity = factor(Salinity, levels = c(1,2), labels = c("Saline","Non-saline")),
    saline_bin = ifelse(Salinity == "Saline", 1, 0),
    
    # Sociodemographics
    Age = factor(Age, levels = c(1,2,3,4,5),
                 labels = c("15–19","20–29","30–39","40–49","���50")),
    Educational_Level = factor(Educational_Level, levels = c(1,2,3,4,5),
                               labels = c("Primary","Secondary","Higher secondary","Graduate","No schooling")),
    Occupation = factor(Occupation, levels = c(1,2,3,4,5),
                        labels = c("Homemaker","Business","Day laborer","Teacher","Service")),
    `Household_Monthly_Income(BDT)` =
      factor(`Household_Monthly_Income(BDT)`, levels = c(1,2,3,4,5),
             labels = c("<7000","7000–15000","15000–25000","25000–40000",">40000")),
    Marital_Status = factor(Marital_Status, levels = c(1,2,3),
                            labels = c("Married","Divorced","Widowed")),
    
    # Cardiovascular/Hydration
    `Blood pressure` = factor(`Blood pressure`, levels = c(1,2), labels = c("Yes","No")),
    `Swelling in hands/ feet` = factor(`Swelling in hands/ feet`, levels = c(1,2,3,4),
                                       labels = c("None","Mild","Moderate","Severe")),
    `Dehydration/Frequent thrist` = factor(`Dehydration/Frequent thrist`, levels = c(1,2,3,4),
                                           labels = c("Never","Sometimes","Often","Always")),
    `Urinary burning sensation` = factor(`Urinary burning sensation`, levels = c(1,2,3,4),
                                         labels = c("Never","Occasionally","Often","Always")),
    
    # Dermatological
    `Skin dryness` = factor(`Skin dryness`, levels = c(1,2,3,4),
                            labels = c("None","Mild","Moderate","Severe")),
    `Skin or Allergy` = factor(`Skin or Allergy`, levels = c(1,2,3,4),
                               labels = c("Never","Sometimes","Often","Always")),
    `Fungal Infection ` = factor(`Fungal Infection`, levels = c(1,2,3),
                                 labels = c("None","Occasionally","Frequent")),
    `Hair Fall` = factor(`Hair Fall`, levels = c(1,2,3,4),
                         labels = c("None","Mild","Moderate","Severe")),
    
    # Maternal health
    `History of Gestational Hypertension` =
      factor(`History of Gestational Hypertension`, levels = c(1,2), labels = c("Yes","No")),
    `History of Eclemsia or preeclamsia` =
      factor(`History of Eclemsia or preeclamsia`, levels = c(1,2), labels = c("Yes","No")),
    `Miscarriage History ` =
      factor(`Miscarriage History`, levels = c(1,2,3,4),
             labels = c("None","Once","Twice","Extreme")),
    ` preterm birth history` =
      factor(`preterm birth history`, levels = c(1,2), labels = c("Yes","No")),
    ` Low birth weight baby` =
      factor(`Low birth weight baby`, levels = c(1,2), labels = c("Yes","No")),
    `Swelling during pregnancy` =
      factor(`Swelling during pregnancy`, levels = c(1,2,3,4),
             labels = c("None","Mild","Moderate","Severe")),
    
    # GI health
    `Diarrhea in last three months` =
      factor(`Diarrhea in last three months`, levels = c(1,2,3,4),
             labels = c("None","Mild","Moderate","Severe")),
    `Indigestional/ abdominal pain` =
      factor(`Indigestional/ abdominal pain`, levels = c(1,2,3,4),
             labels = c("Never","Sometimes","Often","Always")),
    `vomiting frequency` =
      factor(`vomiting frequency`, levels = c(1,2,3,4),
             labels = c("Never","Sometimes","Often","Always")),
    
    # Mental/Psychosocial
    `Sleep disturbance` =
      factor(`Sleep disturbance`, levels = c(1,2,3,4),
             labels = c("Never","Sometimes","Often","Always")),
    `Back pain from carrying water` =
      factor(`Back pain from carrying water`, levels = c(1,2,3,4),
             labels = c("None","Mild","Moderate","Severe"))
  )

# ----------------------------
# 3) Missingness summary (export)
# ----------------------------
missing_tbl <- df %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "n_missing") %>%
  mutate(pct_missing = round(100 * n_missing / nrow(df), 1)) %>%
  arrange(desc(pct_missing))

write_xlsx(list(missingness = missing_tbl), "outputs/missingness_summary.xlsx")

# ==============================================================================
# HELPER: Export gtsummary to Word with test type footnote
# ==============================================================================
export_tbl_word_hybrid <- function(tbl, title, out_path, description = "", 
                                   test_note = ""){
  doc <- read_docx() %>%
    body_add_par(title, style = "heading 1")
  
  if(nchar(description) > 0){
    doc <- doc %>%
      body_add_par(description, style = "Normal")
  }
  
  if(nchar(test_note) > 0){
    doc <- doc %>%
      body_add_par(test_note, style = "Normal")
  }
  
  doc <- doc %>%
    body_add_flextable(as_flex_table(tbl))
  
  print(doc, target = out_path)
}

# ==============================================================================
# 5) TABLE 1: Sociodemographic (HYBRID: Chi-square for multi, Fisher's for binary)
# ==============================================================================
cat("\n========== TABLE 1: SOCIODEMOGRAPHIC CHARACTERISTICS ==========\n")

table1 <- df %>%
  select(Salinity, Age, Marital_Status, Educational_Level, Occupation, 
         `Household_Monthly_Income(BDT)`) %>%
  tbl_summary(
    by = Salinity, 
    statistic = all_categorical() ~ "{n} ({p}%)", 
    missing = "ifany",
    label = list(
      Age ~ "Age group",
      Marital_Status ~ "Marital Status",
      Educational_Level ~ "Educational Level",
      Occupation ~ "Occupation",
      `Household_Monthly_Income(BDT)` ~ "Monthly Household Income (BDT)"
    )
  ) %>%
  add_p(test = list(
    # Multi-category (5 levels): Chi-square test
    Age ~ "chisq.test",
    Educational_Level ~ "chisq.test",
    Occupation ~ "chisq.test",
    `Household_Monthly_Income(BDT)` ~ "chisq.test",
    
    # Small categorical (3 levels): Fisher's exact test
    Marital_Status ~ "fisher.test"
  )) %>%
  bold_labels() %>%
  modify_header(label ~ "**Characteristic**")

export_tbl_word_hybrid(
  table1, 
  "Table 1. Sociodemographic characteristics by salinity exposure",
  "outputs/Table1_Sociodemographic.docx",
  "Comparison of demographic variables between saline-exposed and non-saline communities.",
  "Note: Chi-square test used for multi-category variables (Age, Education, Occupation, Income). 
   Fisher's exact test used for small categorical variable (Marital Status)."
)

cat("✓ Table 1 exported (Hybrid statistical tests)\n")

# ==============================================================================
# 6) TABLE 2: Cardiovascular & Hydration + Figure 2 (2x2)
# ==============================================================================
cat("\n========== TABLE 2: CARDIOVASCULAR & HYDRATION ==========\n")

table2 <- df %>%
  select(Salinity, `Blood pressure`, `Swelling in hands/ feet`,
         `Dehydration/Frequent thrist`, `Urinary burning sensation`) %>%
  tbl_summary(
    by = Salinity, 
    statistic = all_categorical() ~ "{n} ({p}%)", 
    missing = "ifany",
    label = list(
      `Blood pressure` ~ "High Blood Pressure",
      `Swelling in hands/ feet` ~ "Swelling in Hands/Feet",
      `Dehydration/Frequent thrist` ~ "Dehydration/Frequent Thirst",
      `Urinary burning sensation` ~ "Urinary Burning Sensation"
    )
  ) %>%
  add_p(test = list(
    # Binary outcome: Fisher's exact test (2x2)
    `Blood pressure` ~ "fisher.test",
    
    # Ordinal/multi-category (4 levels): Chi-square test
    `Swelling in hands/ feet` ~ "chisq.test",
    `Dehydration/Frequent thrist` ~ "chisq.test",
    `Urinary burning sensation` ~ "chisq.test"
  )) %>%
  bold_labels() %>%
  modify_header(label ~ "**Health Outcome**")

export_tbl_word_hybrid(
  table2, 
  "Table 2. Cardiovascular & hydration-related outcomes by salinity exposure",
  "outputs/Table2_CV_Hydration.docx",
  "Comparison of cardiovascular and hydration health outcomes between exposure groups.",
  "Note: Fisher's exact test used for binary outcome (Blood Pressure). 
   Chi-square test used for ordinal/multi-category outcomes (Swelling, Dehydration, Urinary Burning)."
)

cat("✓ Table 2 exported (Hybrid statistical tests)\n")

# Plot helper
plot_compare_percent <- function(data, var, xlab, title){
  plot_df <- data %>%
    filter(!is.na(Salinity), !is.na(.data[[var]])) %>%
    count(Salinity, .data[[var]], name = "n") %>%
    group_by(Salinity) %>%
    mutate(pct = n / sum(n)) %>%
    ungroup()
  
  ggplot(plot_df, aes(x = .data[[var]], y = pct, fill = Salinity)) +
    geom_col(position = position_dodge(width = 0.85), width = 0.8) +
    scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
    scale_fill_manual(values = c("Saline" = "#E74C3C", "Non-saline" = "#3498DB")) +
    labs(x = xlab, y = "Percentage", title = title) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 25, hjust = 1),
      legend.title = element_blank(),
      plot.title = element_text(face = "bold", size = 11)
    )
}

p2_1 <- plot_compare_percent(df, "Blood pressure", "Blood pressure", "Blood pressure")
p2_2 <- plot_compare_percent(df, "Swelling in hands/ feet", "Swelling hands/feet", "Swelling in hands/feet")
p2_3 <- plot_compare_percent(df, "Dehydration/Frequent thrist", "Frequent thirst", "Dehydration / frequent thirst")
p2_4 <- plot_compare_percent(df, "Urinary burning sensation", "Urinary burning", "Urinary burning sensation")

fig2 <- (p2_1 | p2_2) / (p2_3 | p2_4)
ggsave("outputs/Figure2_Cardiovascular_Effects.png", fig2, width = 12, height = 9, dpi = 300)

cat("✓ Figure 2 saved (2x2 multipanel)\n")

# ==============================================================================
# 7) TABLE 3: Dermatological + Figure 3 (2x2)
# ==============================================================================
cat("\n========== TABLE 3: DERMATOLOGICAL ==========\n")

table3 <- df %>%
  select(Salinity, `Skin dryness`, `Skin or Allergy`, `Fungal Infection `, `Hair Fall`) %>%
  tbl_summary(
    by = Salinity, 
    statistic = all_categorical() ~ "{n} ({p}%)", 
    missing = "ifany",
    label = list(
      `Skin dryness` ~ "Skin Dryness",
      `Skin or Allergy` ~ "Skin Allergy",
      `Fungal Infection ` ~ "Fungal Infection",
      `Hair Fall` ~ "Hair Fall"
    )
  ) %>%
  add_p(test = list(
    # All ordinal/multi-category (3-4 levels): Chi-square test
    `Skin dryness` ~ "chisq.test",
    `Skin or Allergy` ~ "chisq.test",
    `Fungal Infection ` ~ "chisq.test",
    `Hair Fall` ~ "chisq.test"
  )) %>%
  bold_labels() %>%
  modify_header(label ~ "**Health Outcome**")

export_tbl_word_hybrid(
  table3, 
  "Table 3. Dermatological outcomes by salinity exposure",
  "outputs/Table3_Dermatological.docx",
  "Comparison of skin and dermatological health outcomes between exposure groups.",
  "Note: Chi-square test used for all ordinal/multi-category outcomes."
)

cat("✓ Table 3 exported (Hybrid statistical tests)\n")

p3_1 <- plot_compare_percent(df, "Skin dryness", "Skin dryness", "Skin dryness")
p3_2 <- plot_compare_percent(df, "Skin or Allergy", "Skin allergy", "Skin allergy")
p3_3 <- plot_compare_percent(df, "Fungal Infection ", "Fungal infection", "Fungal infection")
p3_4 <- plot_compare_percent(df, "Hair Fall", "Hair fall", "Hair fall")

fig3 <- (p3_1 | p3_2) / (p3_3 | p3_4)
ggsave("outputs/Figure3_Dermatological_Outcomes.png", fig3, width = 12, height = 9, dpi = 300)

cat("✓ Figure 3 saved (2x2 multipanel)\n")

# ==============================================================================
# 8) TABLE 4: Maternal Health
# ==============================================================================
cat("\n========== TABLE 4: MATERNAL HEALTH ==========\n")

table4 <- df %>%
  select(Salinity,
         `History of Gestational Hypertension`,
         `History of Eclemsia or preeclamsia`,
         `Miscarriage History `,
         ` preterm birth history`,
         ` Low birth weight baby`,
         `Swelling during pregnancy`) %>%
  tbl_summary(
    by = Salinity, 
    statistic = all_categorical() ~ "{n} ({p}%)", 
    missing = "ifany",
    label = list(
      `History of Gestational Hypertension` ~ "Gestational Hypertension",
      `History of Eclemsia or preeclamsia` ~ "Eclampsia/Preeclampsia",
      `Miscarriage History ` ~ "Miscarriage History",
      ` preterm birth history` ~ "Preterm Birth History",
      ` Low birth weight baby` ~ "Low Birth Weight Baby",
      `Swelling during pregnancy` ~ "Swelling During Pregnancy"
    )
  ) %>%
  add_p(test = list(
    # Binary outcomes: Fisher's exact test (2x2)
    `History of Gestational Hypertension` ~ "fisher.test",
    `History of Eclemsia or preeclamsia` ~ "fisher.test",
    ` preterm birth history` ~ "fisher.test",
    ` Low birth weight baby` ~ "fisher.test",
    
    # Ordinal outcomes (4 levels): Chi-square test
    `Miscarriage History ` ~ "chisq.test",
    `Swelling during pregnancy` ~ "chisq.test"
  )) %>%
  bold_labels() %>%
  modify_header(label ~ "**Maternal Outcome**")

export_tbl_word_hybrid(
  table4, 
  "Table 4. Maternal health outcomes by salinity exposure",
  "outputs/Table4_Maternal.docx",
  "Comparison of maternal health outcomes between saline-exposed and non-saline communities.",
  "Note: Fisher's exact test used for binary outcomes (Gestational Hypertension, Eclampsia/Preeclampsia, 
   Preterm Birth, Low Birth Weight). Chi-square test used for ordinal outcomes (Miscarriage History, Swelling)."
)

cat("✓ Table 4 exported (Hybrid statistical tests)\n")

# ==============================================================================
# 9) TABLE 5: Gastrointestinal Health
# ==============================================================================
cat("\n========== TABLE 5: GASTROINTESTINAL ==========\n")

table5 <- df %>%
  select(Salinity, `Diarrhea in last three months`, `Indigestional/ abdominal pain`, `vomiting frequency`) %>%
  tbl_summary(
    by = Salinity, 
    statistic = all_categorical() ~ "{n} ({p}%)", 
    missing = "ifany",
    label = list(
      `Diarrhea in last three months` ~ "Diarrhea (Last 3 Months)",
      `Indigestional/ abdominal pain` ~ "Indigestion/Abdominal Pain",
      `vomiting frequency` ~ "Vomiting Frequency"
    )
  ) %>%
  add_p(test = list(
    # All ordinal (4 levels): Chi-square test
    `Diarrhea in last three months` ~ "chisq.test",
    `Indigestional/ abdominal pain` ~ "chisq.test",
    `vomiting frequency` ~ "chisq.test"
  )) %>%
  bold_labels() %>%
  modify_header(label ~ "**GI Symptom**")

export_tbl_word_hybrid(
  table5, 
  "Table 5. Gastrointestinal outcomes by salinity exposure",
  "outputs/Table5_GI.docx",
  "Comparison of gastrointestinal health outcomes between exposure groups.",
  "Note: Chi-square test used for all ordinal outcomes."
)

cat("✓ Table 5 exported (Hybrid statistical tests)\n")

# ==============================================================================
# 10) TABLE 6: Mental Health & Psychosocial
# ==============================================================================
cat("\n========== TABLE 6: MENTAL HEALTH & PSYCHOSOCIAL ==========\n")

table6 <- df %>%
  select(Salinity, `Sleep disturbance`, `Back pain from carrying water`) %>%
  tbl_summary(
    by = Salinity, 
    statistic = all_categorical() ~ "{n} ({p}%)", 
    missing = "ifany",
    label = list(
      `Sleep disturbance` ~ "Sleep Disturbance",
      `Back pain from carrying water` ~ "Back Pain from Carrying Water"
    )
  ) %>%
  add_p(test = list(
    # Both ordinal (4 levels): Chi-square test
    `Sleep disturbance` ~ "chisq.test",
    `Back pain from carrying water` ~ "chisq.test"
  )) %>%
  bold_labels() %>%
  modify_header(label ~ "**Mental Health/Burden Outcome**")

export_tbl_word_hybrid(
  table6, 
  "Table 6. Mental health & psychosocial burden by salinity exposure",
  "outputs/Table6_Mental_Psychosocial.docx",
  "Comparison of mental health and psychosocial burden outcomes between exposure groups.",
  "Note: Chi-square test used for all ordinal outcomes."
)

cat("✓ Table 6 exported (Hybrid statistical tests)\n")

# ==============================================================================
# 11) TABLE 7 (ADVANCED): Maternal outcomes with multiple OR estimates
# Primary: MAOI
# Secondary: GH, PEC, Preterm, LBW
# Columns: Crude OR, Adjusted OR (Age+Edu+Income), IPTW OR, p-values
# ==============================================================================
cat("\n========== TABLE 7: LOGISTIC REGRESSION MODELS (MATERNAL OUTCOMES) ==========\n")

# Create binary outcomes
df_m <- df %>%
  mutate(
    gh = ifelse(`History of Gestational Hypertension` == "Yes", 1, 
                ifelse(`History of Gestational Hypertension` == "No", 0, NA)),
    pec = ifelse(`History of Eclemsia or preeclamsia` == "Yes", 1, 
                 ifelse(`History of Eclemsia or preeclamsia` == "No", 0, NA)),
    preterm = ifelse(` preterm birth history` == "Yes", 1, 
                     ifelse(` preterm birth history` == "No", 0, NA)),
    lbw = ifelse(` Low birth weight baby` == "Yes", 1, 
                 ifelse(` Low birth weight baby` == "No", 0, NA)),
    MAOI = case_when(
      gh==1 | pec==1 | preterm==1 | lbw==1 ~ 1,
      gh==0 & pec==0 & preterm==0 & lbw==0 ~ 0,
      TRUE ~ NA_real_
    ),
    
    # Ordinal numeric covariates
    Age_ord = as.numeric(Age),
    Edu_ord = as.numeric(Educational_Level),
    Inc_ord = as.numeric(`Household_Monthly_Income(BDT)`)
  )

outcomes <- c(
  "MAOI" = "Maternal Adverse Outcomes Index (MAOI)",
  "gh" = "History of gestational hypertension",
  "pec" = "History of preeclampsia/eclampsia",
  "preterm" = "Preterm birth history",
  "lbw" = "Low birth weight history"
)

# ==============================================================================
# IPTW WEIGHTS VIA PROPENSITY SCORE
# ==============================================================================
w_out <- weightit(
  saline_bin ~ Age_ord + Edu_ord + Inc_ord,
  data = df_m,
  method = "ps",
  estimand = "ATE"
)

df_m$w_iptw <- w_out$weights

# Truncate extreme weights
q <- quantile(df_m$w_iptw, probs = c(0.01, 0.99), na.rm = TRUE)
df_m$w_iptw_trunc <- pmin(pmax(df_m$w_iptw, q[1]), q[2])

cat(sprintf("IPTW weights computed. Range (truncated): [%.3f, %.3f]\n", 
            min(df_m$w_iptw_trunc, na.rm=TRUE), max(df_m$w_iptw_trunc, na.rm=TRUE)))

# ==============================================================================
# HELPER: Extract odds ratio from logistic model
# ==============================================================================
get_or <- function(mod, term = "saline_bin"){
  est <- coef(mod)[term]
  se <- sqrt(vcov(mod)[term, term])
  tibble(
    OR = exp(est),
    lo = exp(est - 1.96*se),
    hi = exp(est + 1.96*se),
    p = summary(mod)$coefficients[term, "Pr(>|z|)"]
  )
}

# ==============================================================================
# RUN ALL LOGISTIC REGRESSION MODELS
# ==============================================================================
tab7 <- lapply(names(outcomes), function(y){
  
  cat(sprintf("  Fitting models for: %s\n", outcomes[[y]]))
  
  d0 <- df_m %>% filter(!is.na(.data[[y]]), !is.na(saline_bin))
  
  # --------
  # MODEL 1: CRUDE (unadjusted)
  # --------
  m_crude <- glm(as.formula(paste0(y, " ~ saline_bin")), 
                 data = d0, family = binomial)
  crude <- get_or(m_crude)
  
  # --------
  # MODEL 2: ADJUSTED (age + education + income)
  # --------
  d1 <- d0 %>% filter(!is.na(Age_ord), !is.na(Edu_ord), !is.na(Inc_ord))
  m_adj <- glm(as.formula(paste0(y, " ~ saline_bin + Age_ord + Edu_ord + Inc_ord")),
               data = d1, family = binomial)
  adj <- get_or(m_adj)
  
  # --------
  # MODEL 3: IPTW (inverse probability of treatment weights)
  # --------
  dW <- d0 %>% filter(!is.na(w_iptw_trunc))
  m_w <- glm(as.formula(paste0(y, " ~ saline_bin")),
             data = dW, family = binomial, weights = w_iptw_trunc)
  iptw <- get_or(m_w)
  
  # --------
  # COMPILE RESULTS
  # --------
  tibble(
    Outcome = outcomes[[y]],
    `Crude OR` = sprintf("%.2f", crude$OR),
    `Crude 95% CI` = sprintf("%.2f–%.2f", crude$lo, crude$hi),
    `Crude p` = sprintf("%.4f", crude$p),
    `Adjusted OR` = sprintf("%.2f", adj$OR),
    `Adjusted 95% CI` = sprintf("%.2f–%.2f", adj$lo, adj$hi),
    `Adjusted p` = sprintf("%.4f", adj$p),
    `IPTW OR` = sprintf("%.2f", iptw$OR),
    `IPTW 95% CI` = sprintf("%.2f–%.2f", iptw$lo, iptw$hi),
    `IPTW p` = sprintf("%.4f", iptw$p),
    `N` = nrow(d1)
  )
}) %>% bind_rows()

# Save Table 7 to Excel
write_xlsx(list(Table7 = tab7), "outputs/Table7_Maternal_ORs.xlsx")

# Save Table 7 to Word document
doc7 <- read_docx() %>%
  body_add_par("Table 7. Association between salinity exposure and maternal outcomes (odds ratios)", 
               style = "heading 1") %>%
  body_add_par("Crude OR: Unadjusted logistic regression. Adjusted OR: Adjusted for age, education, 
               and household income (ordinal coding). IPTW OR: Inverse probability of treatment weights 
               using propensity scores (Average Treatment Effect), truncated at 1st/99th percentiles. 
               Reference: Non-saline exposure.", 
               style = "Normal") %>%
  body_add_flextable(flextable(tab7) %>% autofit())

print(doc7, target = "outputs/Table7_Maternal_ORs.docx")

cat("✓ Table 7 exported (Logistic regression results)\n")

# ==============================================================================
# 12) FIGURE 4: Forest Plot of Adjusted ORs
# ==============================================================================
cat("\n========== FIGURE 4: FOREST PLOT ==========\n")

# Extract numeric values for forest plot
forest_df <- tab7 %>%
  transmute(
    Outcome,
    OR = as.numeric(str_extract(`Adjusted OR`, "^[0-9.]+")),
    lo = as.numeric(str_extract(`Adjusted 95% CI`, "^[0-9.]+")),
    hi = as.numeric(str_extract(`Adjusted 95% CI`, "(?<=–)[0-9.]+$")),
    p_val = as.numeric(`Adjusted p`)
  ) %>%
  mutate(
    sig = ifelse(p_val < 0.05, "p < 0.05", "p ≥ 0.05")
  )

fig4 <- ggplot(forest_df, aes(y = reorder(Outcome, OR), x = OR, color = sig)) +
  
  # Points (odds ratios)
  geom_point(size = 3) +
  
  # Error bars (95% CI)
  geom_errorbar(
    aes(xmin = lo, xmax = hi),
    height = 0.25,
    width = 0.1,
    size = 1
  ) +
  
  # Reference line at OR = 1
  geom_vline(xintercept = 1, linetype = "dashed", color = "black", size = 0.8) +
  
  # Log scale for x-axis
  scale_x_log10(
    breaks = c(0.1, 0.5, 1, 2, 5, 10),
    labels = c("0.1", "0.5", "1.0", "2.0", "5.0", "10.0")
  ) +
  
  # Colors for significance
  scale_color_manual(
    values = c("p < 0.05" = "#E74C3C", "p ≥ 0.05" = "#95A5A6"),
    name = "Statistical Significance"
  ) +
  
  # Labels and theme
  labs(
    x = "Adjusted Odds Ratio (log scale, 95% CI)",
    y = NULL,
    title = "Maternal Outcomes Associated with Salinity Exposure",
    subtitle = "Adjusted for age, education, and household income",
    caption = "Reference: Non-saline exposure"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle = element_text(size = 11, color = "gray60", hjust = 0),
    plot.caption = element_text(size = 9, color = "gray50"),
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 10),
    legend.position = "right",
    panel.grid.major.x = element_line(color = "gray90", size = 0.3),
    panel.grid.minor = element_blank()
  )

ggsave("outputs/Figure4_Maternal_Forest.png", fig4, width = 11, height = 6, dpi = 300)

cat("✓ Figure 4 saved (Forest plot with significance highlighting)\n")

# ==============================================================================
# FINAL SUMMARY & OUTPUT MANIFEST
# ==============================================================================
cat("\n", strrep("=", 80), "\n")
cat("ANALYSIS PIPELINE COMPLETE - HYBRID STATISTICAL TESTING VERSION\n")
cat(strrep("=", 80), "\n\n")

output_manifest <- data.frame(
  File = c(
    "missingness_summary.xlsx",
    "Table1_Sociodemographic.docx",
    "Table2_CV_Hydration.docx",
    "Table3_Dermatological.docx",
    "Table4_Maternal.docx",
    "Table5_GI.docx",
    "Table6_Mental_Psychosocial.docx",
    "Table7_Maternal_ORs.xlsx",
    "Table7_Maternal_ORs.docx",
    "Figure2_Cardiovascular_Effects.png",
    "Figure3_Dermatological_Outcomes.png",
    "Figure4_Maternal_Forest.png"
  ),
  Description = c(
    "Data quality assessment - missing data by variable",
    "Sociodemographic characteristics (Hybrid tests: Chi-square for multi-category, Fisher's for binary)",
    "Cardiovascular & hydration outcomes (Hybrid tests)",
    "Dermatological health outcomes (Hybrid tests)",
    "Maternal health outcomes (Hybrid tests: Fisher's for binary, Chi-square for ordinal)",
    "Gastrointestinal outcomes (Chi-square for all ordinal)",
    "Mental health & psychosocial burden (Chi-square for all ordinal)",
    "Logistic regression results (crude, adjusted, IPTW ORs)",
    "Logistic regression results in Word format",
    "Multipanel figure: Cardiovascular outcomes (2×2)",
    "Multipanel figure: Dermatological outcomes (2×2)",
    "Forest plot: Maternal outcome adjusted odds ratios"
  ),
  Test_Type = c(
    "N/A",
    "Chi-square (age, education, occupation, income) + Fisher's (marital status)",
    "Fisher's (blood pressure) + Chi-square (swelling, dehydration, urinary)",
    "Chi-square (all)",
    "Fisher's (binary outcomes) + Chi-square (ordinal outcomes)",
    "Chi-square (all)",
    "Chi-square (all)",
    "Logistic Regression",
    "Logistic Regression",
    "Visualization",
    "Visualization",
    "Visualization"
  )
)

cat("Output Files (saved in ./outputs/):\n")
cat(strrep("-", 80), "\n")
print(output_manifest)
cat("\n")

cat("KEY STATISTICAL APPROACH:\n")
cat(strrep("-", 80), "\n")
cat("✓ Fisher's Exact Test:     Binary outcomes (2×2 tables)\n")
cat("✓ Fisher's Exact Test:     Small categorical variables (3 categories)\n")
cat("✓ Chi-Square Test:         Multi-category variables (4+ categories)\n")
cat("✓ Chi-Square Test:         Ordinal outcomes with 3+ levels\n")
cat("✓ Propensity Score IPTW:   Causal inference for logistic regression\n\n")

cat("TABLE TEST SUMMARY:\n")
cat(strrep("-", 80), "\n")
cat("Table 1: Chi-square (Age, Education, Occupation, Income) + Fisher's (Marital)\n")
cat("Table 2: Fisher's (Blood Pressure) + Chi-square (Swelling, Dehydration, Urinary)\n")
cat("Table 3: Chi-square (all dermatological)\n")
cat("Table 4: Fisher's (Binary outcomes) + Chi-square (Miscarriage, Swelling)\n")
cat("Table 5: Chi-square (all GI)\n")
cat("Table 6: Chi-square (all mental health)\n")
cat("Table 7: Logistic regression (crude, adjusted, IPTW)\n\n")

cat("ANALYSIS TIMESTAMP: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n\n")

cat("✓ Analysis complete! Review outputs in ./outputs/ before journal submission.\n")

################################################################################
# END OF ANALYSIS SCRIPT (HYBRID STATISTICAL TESTING VERSION)
################################################################################

