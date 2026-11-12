library(readr)
library(dplyr)

forms <- read_csv("cldf/forms.csv", show_col_types = FALSE)
languages <- read_csv("cldf/languages.csv", show_col_types = FALSE) |>
  rename(Language_ID = ID, Language = Name)
concepts <- read_csv("cldf/parameters.csv", show_col_types = FALSE) |>
  rename(Parameter_ID = ID, Concept = Name)

joined <- forms |>
  left_join(
    languages |> select(Language_ID, Language, Family, Macroarea),
    by = "Language_ID"
  ) |>
  left_join(
    concepts |>
      select(Parameter_ID, Concept, Semantic_field, Semantic_category),
    by = "Parameter_ID"
  )

# Cleaning: remove concepts that only have a few forms (<40 forms)

cleaned <- joined |>
  group_by(Parameter_ID) |>
  filter(n() >= 40) |>
  ungroup()

# Calculate summary statistics for each concept

summary_by_concept <- cleaned |>
  group_by(Parameter_ID, Concept, Semantic_category, Semantic_field) |>
  summarize(
    form_rows = n(),
    scored_rows = sum(!is.na(Borrowed_score)),
    mean_borrowed_score = mean(Borrowed_score),
    median_borrowed_score = median(Borrowed_score),
    sd_borrowed_score = sd(Borrowed_score),
    .groups = "drop"
  ) |>
  arrange(desc(mean_borrowed_score))

# Calculate summary statistics by semantic category

summary_by_semantic_category <- cleaned |>
  group_by(Semantic_category) |>
  summarize(
    form_rows = n(),
    scored_rows = sum(!is.na(Borrowed_score)),
    mean_borrowed_score = mean(Borrowed_score),
    median_borrowed_score = median(Borrowed_score),
    sd_borrowed_score = sd(Borrowed_score),
    .groups = "drop"
  ) |>
  arrange(desc(mean_borrowed_score))

# Calculate summary statistics by semantic field

summary_by_semantic_field <- cleaned |>
  group_by(Semantic_field) |>
  summarize(
    form_rows = n(),
    scored_rows = sum(!is.na(Borrowed_score)),
    mean_borrowed_score = mean(Borrowed_score),
    median_borrowed_score = median(Borrowed_score),
    sd_borrowed_score = sd(Borrowed_score),
    .groups = "drop"
  ) |>
  arrange(desc(mean_borrowed_score))
