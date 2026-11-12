library(ggrepel)
library(readr)
library(dplyr)
library(ggplot2)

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

# Box and whisker plot of semantic categories

summary_by_concept |>
  filter(!is.na(mean_borrowed_score), !is.na(Semantic_category)) |>
  ggplot(aes(
    x = reorder(Semantic_category, mean_borrowed_score, FUN = median),
    y = mean_borrowed_score
  )) +
  geom_boxplot() +
  coord_flip() +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.25)) +
  labs(x = "Semantic category", y = "Mean borrowed score per concept") +
  theme_minimal()

# Scatter plot of semantic fields

summary_by_semantic_field |>
  filter(!is.na(scored_rows), !is.na(mean_borrowed_score)) |>
  ggplot(aes(
    x = scored_rows,
    y = mean_borrowed_score,
    label = Semantic_field
  )) +
  geom_point() +
  geom_text_repel(max.overlaps = Inf) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    x = "Number of scored forms",
    y = "Mean borrowed score",
    title = "Mean borrowed score by semantic field"
  ) +
  theme_minimal()
