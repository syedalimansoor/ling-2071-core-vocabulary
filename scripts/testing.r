getwd()
file.exists("cldf/forms.csv")

install.packages(c("readr", "dplyr"))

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

# Calculate the mean borrowed score of each language

language_summary <- joined |>
  group_by(Language) |>
  summarize(
    form_rows = n(),
    scored_rows = sum(!is.na(Borrowed_score)),
    mean_borrowed_score = if (all(is.na(Borrowed_score))) {
      NA_real_
    } else {
      mean(Borrowed_score, na.rm = TRUE)
    },
    .groups = "drop"
  ) |>
  arrange(desc(mean_borrowed_score))

# Calculate the mean borrowed score of each concept

concept_summary <- joined |>
  group_by(Concept, Semantic_category, Semantic_field) |>
  summarize(
    form_rows = n(),
    scored_rows = sum(!is.na(Borrowed_score)),
    mean_borrowed_score = if (all(is.na(Borrowed_score))) {
      NA_real_
    } else {
      mean(Borrowed_score, na.rm = TRUE)
    },
    .groups = "drop"
  ) |>
  filter(
    form_rows > 40
  ) |>
  arrange(desc(mean_borrowed_score))
