library(tidyverse)
library(scales)

wold_41 <- read_csv(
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

n_total <- nrow(wold_41)

# ---------------------------------------------------------
# Figure 1: Histogram with 0.20 and 0.60 Thresholds
# ---------------------------------------------------------
p1 <- ggplot(wold_41, aes(x = Borrowed_Score)) +
  geom_histogram(
    binwidth = 0.05,
    fill = "#475569",
    color = "white",
    boundary = 0
  ) +
  geom_vline(
    xintercept = 0.20,
    linetype = "dashed",
    color = "#16A34A",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = 0.60,
    linetype = "dashed",
    color = "#DC2626",
    linewidth = 1
  ) +
  annotate(
    "text",
    x = 0.10,
    y = Inf,
    label = "Rarely Borrowed\n(<= 0.20)",
    vjust = 1.5,
    color = "#16A34A",
    fontface = "bold",
    size = 3.5
  ) +
  annotate(
    "text",
    x = 0.72,
    y = Inf,
    label = "Frequently Borrowed\n(>= 0.60)",
    vjust = 1.5,
    color = "#DC2626",
    fontface = "bold",
    size = 3.5
  ) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1)) +
  labs(
    title = paste0(
      "Borrowed Score Distribution for Universally Attested Concepts (N = ",
      n_total,
      ")"
    ),
    subtitle = "Restricted to concepts present in all 41 WOLD languages; dashed lines mark 0.20 and 0.60 cutoffs",
    x = "Borrowed Score (0 = Never Borrowed, 1 = Always Borrowed)",
    y = "Number of Concepts"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  "output/figures/01_histogram_41langs.png",
  p1,
  width = 8.5,
  height = 5,
  dpi = 300
)

# ---------------------------------------------------------
# Figure 2: Horizontal Boxplots Across Semantic Fields
# ---------------------------------------------------------
p2 <- wold_41 %>%
  mutate(
    Semantic_Field = fct_reorder(Semantic_Field, Borrowed_Score, .fun = median)
  ) %>%
  ggplot(aes(x = Borrowed_Score, y = Semantic_Field)) +
  geom_boxplot(fill = "#3B82F6", alpha = 0.75, outlier.size = 1.2) +
  geom_vline(
    xintercept = 0.20,
    linetype = "dashed",
    color = "#16A34A",
    alpha = 0.8
  ) +
  geom_vline(
    xintercept = 0.60,
    linetype = "dashed",
    color = "#DC2626",
    alpha = 0.8
  ) +
  labs(
    title = paste0(
      "Borrowability Across Semantic Fields (41-Language Subset, N = ",
      n_total,
      ")"
    ),
    subtitle = "Ordered by median borrowed score; dashed lines show 0.20 and 0.60 cutoffs",
    x = "Borrowed Score",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  "output/figures/02_semantic_fields_boxplot.png",
  p2,
  width = 9.5,
  height = 7,
  dpi = 300
)

# ---------------------------------------------------------
# Figure 3: Chi-Square Standardized Residuals Heatmap (Semantic Fields)
# ---------------------------------------------------------
tab_field <- table(
  wold_41$Semantic_Field,
  droplevels(wold_41$Borrowability_Tier)
)
chi_field_raw <- chisq.test(tab_field)

heatmap_field_df <- as.data.frame(tab_field) %>%
  rename(Semantic_Field = Var1, Borrowability_Tier = Var2, Count = Freq) %>%
  left_join(
    as.data.frame(chi_field_raw$stdres) %>%
      rename(
        Semantic_Field = Var1,
        Borrowability_Tier = Var2,
        Std_Residual = Freq
      ),
    by = c("Semantic_Field", "Borrowability_Tier")
  ) %>%
  group_by(Semantic_Field) %>%
  mutate(
    Total = sum(Count),
    Row_Pct = round(Count / Total * 100, 1),
    Field_Label = paste0(Semantic_Field, " (n=", Total, ")")
  ) %>%
  ungroup()

field_order_heat <- heatmap_field_df %>%
  filter(Borrowability_Tier == "Rarely Borrowed (<= 0.20)") %>%
  arrange(Row_Pct, Total) %>%
  pull(Field_Label)

p3_heat <- ggplot(
  heatmap_field_df,
  aes(
    x = Borrowability_Tier,
    y = factor(Field_Label, levels = field_order_heat),
    fill = Std_Residual
  )
) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(
    aes(
      label = paste0(Count, " (", Row_Pct, "%) | z=", round(Std_Residual, 1))
    ),
    size = 3.1,
    fontface = "bold",
    color = "#0F172A"
  ) +
  scale_fill_gradient2(
    low = "#FCA5A5",
    mid = "#F8FAFC",
    high = "#93C5FD",
    midpoint = 0,
    name = "Std. Residual (z)"
  ) +
  labs(
    title = "Chi-Square Analysis: Semantic Field × Borrowability Tier (N = 378)",
    subtitle = "Ordered by % Rarely Borrowed (<= 0.20); blue cells (z > +2) significantly exceed chance",
    x = "Borrowability Tier (0.20 / 0.60 Thresholds)",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), panel.grid = element_blank())

ggsave(
  "output/figures/03_chisquare_heatmap_fields.png",
  p3_heat,
  width = 10.5,
  height = 8,
  dpi = 300
)

# ---------------------------------------------------------
# Figure 4: Top 15 Least Borrowed Concepts (N = 378)
# ---------------------------------------------------------
least_15 <- wold_41 %>%
  arrange(Borrowed_Score, Meaning_ID) %>%
  slice_head(n = 15)

p4_least <- ggplot(
  least_15,
  aes(
    x = Borrowed_Score,
    y = fct_reorder(Concept, -Borrowed_Score),
    color = Semantic_Field
  )
) +
  annotate(
    "rect",
    xmin = 0,
    xmax = 0.20,
    ymin = -Inf,
    ymax = Inf,
    fill = "#16A34A",
    alpha = 0.06
  ) +
  geom_segment(
    aes(x = 0, xend = Borrowed_Score, yend = Concept),
    color = "#CBD5E1",
    linewidth = 1
  ) +
  geom_point(size = 3.8) +
  geom_text(
    aes(label = paste0(round(Borrowed_Score, 3), " (", Word_Class, ")")),
    hjust = -0.18,
    size = 3.2,
    color = "#1E293B"
  ) +
  geom_vline(
    xintercept = 0.20,
    linetype = "dashed",
    color = "#16A34A",
    linewidth = 0.8
  ) +
  scale_x_continuous(limits = c(0, 0.24), breaks = seq(0, 0.20, by = 0.05)) +
  labs(
    title = "Top 15 Least Borrowed Concepts Across All 41 Languages (N = 378)",
    subtitle = "Zero concepts scored 0.00 across all 41 languages; lowest items sit just above 0.01",
    x = "Borrowed Score",
    y = NULL,
    color = "Semantic Field"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  "output/figures/04_top15_least_borrowed.png",
  p4_least,
  width = 9.5,
  height = 5.5,
  dpi = 300
)

# ---------------------------------------------------------
# Figure 5: Top 15 Most Borrowed Concepts (N = 378)
# ---------------------------------------------------------
most_15 <- wold_41 %>%
  arrange(desc(Borrowed_Score), Meaning_ID) %>%
  slice_head(n = 15)

p5_most <- ggplot(
  most_15,
  aes(
    x = Borrowed_Score,
    y = fct_reorder(Concept, Borrowed_Score),
    color = Semantic_Field
  )
) +
  geom_segment(
    aes(x = 0, xend = Borrowed_Score, yend = Concept),
    color = "#CBD5E1",
    linewidth = 1
  ) +
  geom_point(size = 3.8) +
  geom_text(
    aes(label = paste0(round(Borrowed_Score, 3), " (", Word_Class, ")")),
    hjust = -0.18,
    size = 3.2,
    color = "#1E293B"
  ) +
  geom_vline(
    xintercept = 0.20,
    linetype = "dashed",
    color = "#16A34A",
    linewidth = 0.8
  ) +
  geom_vline(
    xintercept = 0.60,
    linetype = "dashed",
    color = "#DC2626",
    linewidth = 0.8
  ) +
  scale_x_continuous(limits = c(0, 0.85), breaks = seq(0, 0.8, by = 0.2)) +
  labs(
    title = "Top 15 Most Borrowed Concepts Across All 41 Languages (N = 378)",
    subtitle = "Dashed lines mark 0.20 (Rarely Borrowed) and 0.60 (Frequently Borrowed) cutoffs",
    x = "Borrowed Score",
    y = NULL,
    color = "Semantic Field"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  "output/figures/05_top15_most_borrowed.png",
  p5_most,
  width = 9.5,
  height = 5.5,
  dpi = 300
)

cat("All figures exported successfully.\n")
