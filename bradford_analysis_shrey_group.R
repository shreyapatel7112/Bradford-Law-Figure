# Bradford's Law of Scattering Analysis
# Author Group: Shrey, Sophia, Hansika
# Purpose: Identify the core journals publishing the majority of articles

# -----------------------------
# 1. Install/load packages
# -----------------------------
packages <- c("readxl", "dplyr", "stringr", "ggplot2", "scales")

for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# -----------------------------
# 2. Import datasets
# -----------------------------
# Make sure these files are in your working directory
wos <- read_excel("WOS sheet - 5_22_26.xlsx")
scopus <- read_excel("Scopus Data Extraction - 5_23_26.xlsx")

# -----------------------------
# 3. Extract and standardize journal/source titles
# -----------------------------
wos_journals <- wos %>%
  select(Journal = `Source Title`)

scopus_journals <- scopus %>%
  select(Journal = `Source title`)

all_journals <- bind_rows(wos_journals, scopus_journals) %>%
  filter(!is.na(Journal), Journal != "") %>%
  mutate(
    Journal = str_squish(Journal),
    Journal = str_to_title(Journal)
  )

# Optional manual cleanup for common title-format issues
all_journals <- all_journals %>%
  mutate(
    Journal = case_when(
      str_detect(Journal, regex("journal of neural engineering", ignore_case = TRUE)) ~ "Journal of Neural Engineering",
      str_detect(Journal, regex("frontiers in human neuroscience", ignore_case = TRUE)) ~ "Frontiers in Human Neuroscience",
      str_detect(Journal, regex("frontiers in neuroscience", ignore_case = TRUE)) ~ "Frontiers in Neuroscience",
      str_detect(Journal, regex("scientific reports", ignore_case = TRUE)) ~ "Scientific Reports",
      str_detect(Journal, regex("brain-computer interfaces", ignore_case = TRUE)) ~ "Brain-Computer Interfaces",
      TRUE ~ Journal
    )
  )

# -----------------------------
# 4. Count publications per journal
# -----------------------------
journal_counts <- all_journals %>%
  count(Journal, name = "Articles") %>%
  arrange(desc(Articles), Journal) %>%
  mutate(
    Rank = row_number(),
    Cumulative_Articles = cumsum(Articles),
    Total_Articles = sum(Articles),
    Cumulative_Percent = Cumulative_Articles / Total_Articles * 100
  )

# -----------------------------
# 5. Create Bradford zones
# -----------------------------
total_articles <- sum(journal_counts$Articles)
zone_size <- total_articles / 3

journal_counts <- journal_counts %>%
  mutate(
    Bradford_Zone = case_when(
      Cumulative_Articles <= zone_size ~ "Core Zone",
      Cumulative_Articles <= 2 * zone_size ~ "Zone 2",
      TRUE ~ "Zone 3"
    )
  )

# Print summary tables
print(journal_counts)

zone_summary <- journal_counts %>%
  group_by(Bradford_Zone) %>%
  summarise(
    Number_of_Journals = n(),
    Number_of_Articles = sum(Articles),
    .groups = "drop"
  )

print(zone_summary)

# Save tables
write.csv(journal_counts, "bradford_journal_counts.csv", row.names = FALSE)
write.csv(zone_summary, "bradford_zone_summary.csv", row.names = FALSE)

# -----------------------------
# 6. Create publication-ready figure
# -----------------------------
bradford_plot <- ggplot(journal_counts, aes(x = Rank, y = Cumulative_Articles)) +
  geom_line(color = "#1F77B4", linewidth = 1.2) +
  geom_point(aes(color = Bradford_Zone), size = 2.3) +
  scale_color_manual(values = c(
    "Core Zone" = "#08306B",
    "Zone 2" = "#4292C6",
    "Zone 3" = "#9ECAE1"
  )) +
  labs(
    title = "Bradford's Law of Scattering",
    subtitle = "Core journals publishing the majority of articles in the combined WoS and Scopus dataset",
    x = "Journal Rank by Number of Articles",
    y = "Cumulative Number of Articles",
    color = "Bradford Zone"
  ) +
  theme_minimal(base_family = "Helvetica") +
  theme(
    plot.title = element_text(size = 18, face = "bold"),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10)
  )

print(bradford_plot)

ggsave(
  filename = "bradford_law_figure.png",
  plot = bradford_plot,
  width = 9,
  height = 6,
  dpi = 300
)

# -----------------------------
# 7. Optional bar chart of top journals
# -----------------------------
top_journals <- journal_counts %>%
  slice_max(order_by = Articles, n = 15)

top_journal_plot <- ggplot(top_journals, aes(x = reorder(Journal, Articles), y = Articles)) +
  geom_col(fill = "#1F77B4") +
  coord_flip() +
  labs(
    title = "Top Journals by Publication Count",
    x = "Journal",
    y = "Number of Articles"
  ) +
  theme_minimal(base_family = "Helvetica") +
  theme(
    plot.title = element_text(size = 18, face = "bold"),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  )

print(top_journal_plot)

ggsave(
  filename = "top_journals_bar_chart.png",
  plot = top_journal_plot,
  width = 9,
  height = 6,
  dpi = 300
)
