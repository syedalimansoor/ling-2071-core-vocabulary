library(tidyverse)
library(rstatix)

# 1. Load compiled dataset
concepts <- read_csv(
  "output/concepts_with_41_lang_entries.csv",
  show_col_types = FALSE
) %>%
  mutate(
    Borrowability_Tier = factor(
      Borrowability_Tier,
      levels = c(
        "Rarely Borrowed (<= 0.20)",
        "Moderately Borrowed (0.21–0.59)",
        "Frequently Borrowed (>= 0.60)"
      )
    )
  )

# ---------------------------------------------------------
# 2. Overall Descriptives, Normality & Tier Breakdown
# ---------------------------------------------------------
cat("\n--- SHAPIRO-WILK NORMALITY TEST ---\n")
print(shapiro.test(concepts$Borrowed_Score))

cat("\n--- OVERALL SUMMARY STATISTICS ---\n")
concepts %>%
  summarise(
    N = n(),
    Zero_Score_Count = sum(Borrowed_Score == 0),
    Median = round(median(Borrowed_Score), 3),
    IQR = round(IQR(Borrowed_Score), 3),
    Mean = round(mean(Borrowed_Score), 3),
    SD = round(sd(Borrowed_Score), 3),
    Min = min(Borrowed_Score),
    Max = max(Borrowed_Score)
  ) %>%
  print()

cat("\n--- BORROWABILITY TIER COUNTS (0.20 / 0.60 CUTOFFS) ---\n")
concepts %>%
  count(Borrowability_Tier) %>%
  mutate(Percentage = round(n / sum(n) * 100, 2)) %>%
  print()

# ---------------------------------------------------------
# 3. Non-Parametric Comparisons (Kruskal-Wallis & Mann-Whitney U)
# ---------------------------------------------------------
cat("\n--- KRUSKAL-WALLIS: SEMANTIC FIELD ---\n")
print(kruskal.test(Borrowed_Score ~ Semantic_Field, data = concepts))
print(concepts %>% kruskal_effsize(Borrowed_Score ~ Semantic_Field))

field_summary <- concepts %>%
  group_by(Semantic_Field) %>%
  summarise(
    Total_Concepts = n(),
    Median = round(median(Borrowed_Score), 3),
    IQR = round(IQR(Borrowed_Score), 3),
    Mean = round(mean(Borrowed_Score), 3),
    Rarely_n = sum(Borrowed_Score <= 0.20),
    Rarely_Pct = round(mean(Borrowed_Score <= 0.20) * 100, 1),
    Mod_n = sum(Borrowed_Score > 0.20 & Borrowed_Score < 0.60),
    Freq_n = sum(Borrowed_Score >= 0.60),
    Freq_Pct = round(mean(Borrowed_Score >= 0.60) * 100, 1)
  ) %>%
  arrange(desc(Rarely_Pct), Median)

print(field_summary, n = 24)
write_csv(field_summary, "output/table_semantic_field_summary.csv")

# ---------------------------------------------------------
# 4. Chi-Square Tests of Independence (0.20 / 0.60 Cutoffs)
# ---------------------------------------------------------
cat("\n--- CHI-SQUARE: SEMANTIC FIELD x BORROWABILITY TIER ---\n")
tab_field <- table(
  concepts$Semantic_Field,
  droplevels(concepts$Borrowability_Tier)
)
chi_field <- chisq.test(tab_field, simulate.p.value = TRUE, B = 10000)
print(chi_field)
cat("Cramer's V (Semantic Field):", round(cramer_v(tab_field), 3), "\n")
print(round(chi_field$stdres, 2))

# ---------------------------------------------------------
# 5. Export Top 15 Least & Most Borrowed Concepts (N = 378)
# ---------------------------------------------------------
least_15 <- concepts %>%
  arrange(Borrowed_Score, Meaning_ID) %>%
  slice_head(n = 15)

most_15 <- concepts %>%
  arrange(desc(Borrowed_Score), Meaning_ID) %>%
  slice_head(n = 15)

write_csv(least_15, "output/top15_least_borrowed.csv")
write_csv(most_15, "output/top15_most_borrowed.csv")
