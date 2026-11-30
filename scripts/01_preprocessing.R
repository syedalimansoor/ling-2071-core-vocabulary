library(tidyverse)

# 1. Load raw WOLD CLDF files
parameters <- read_csv("cldf/parameters.csv", show_col_types = FALSE)
forms <- read_csv("cldf/forms.csv", show_col_types = FALSE)

# 2. Count distinct languages attesting each meaning in forms.csv
coverage_df <- forms %>%
  filter(!is.na(Parameter_ID), !is.na(Language_ID)) %>%
  group_by(Parameter_ID) %>%
  summarise(N_Languages = n_distinct(Language_ID), .groups = "drop")

# 3. Filter to concepts with entries in all 41 languages & apply 0.20 / 0.60 thresholds
wold_41 <- parameters %>%
  select(
    Meaning_ID = ID,
    Concept = Name,
    Borrowed_Score = Borrowed_score,
    Semantic_Field = Semantic_field,
    Word_Class = Semantic_category
  ) %>%
  filter(!is.na(Borrowed_Score)) %>%
  left_join(coverage_df, by = c("Meaning_ID" = "Parameter_ID")) %>%
  filter(N_Languages == 41) %>%
  mutate(
    Concept_clean = str_to_lower(str_trim(Concept)),
    Borrowability_Tier = factor(
      case_when(
        Borrowed_Score <= 0.20 ~ "Rarely Borrowed (<= 0.20)",
        Borrowed_Score >= 0.60 ~ "Frequently Borrowed (>= 0.60)",
        TRUE ~ "Moderately Borrowed (0.21–0.59)"
      ),
      levels = c(
        "Rarely Borrowed (<= 0.20)",
        "Moderately Borrowed (0.21–0.59)",
        "Frequently Borrowed (>= 0.60)"
      )
    )
  ) %>%
  select(-Concept_clean)

# 5. Export compiled spreadsheet
write_csv(wold_41, "output/concepts_with_41_lang_entries.csv")
cat(
  "Saved concepts_with_41_lang_entries.csv with",
  nrow(wold_41),
  "concepts.\n"
)
