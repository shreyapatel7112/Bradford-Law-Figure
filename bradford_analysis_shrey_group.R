# Bradford's Law of Scattering
# Updated combined Web of Science + Scopus dataset
# Produces the bar graph matching the final figure style

# Install packages if needed
packages <- c("readxl", "dplyr", "stringr", "ggplot2")

for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# -----------------------------
# 1. Import the updated datasets
# -----------------------------

wos <- read_excel("WOS sheet - 5_22_26(1).xlsx")
scopus <- read_excel("Scopus Data Extraction - 5_23_26 (1).xlsx")

# -----------------------------
# 2. Extract journal titles
# -----------------------------

wos_journals <- wos %>%
  transmute(Journal = `Source Title`)

scopus_journals <- scopus %>%
  transmute(Journal = `Source title`)

# -----------------------------
# 3. Combine and clean journal names
# -----------------------------

all_journals <- bind_rows(wos_journals, scopus_journals) %>%
  filter(!is.na(Journal), Journal != "") %>%
  mutate(
    Journal = str_squish(Journal),
    Journal = str_to_title(Journal),

    # Standardize common journal-name variants
    Journal = case_when(
      str_detect(
        Journal,
        regex("journal of neural engineering", ignore_case = TRUE)
      ) ~ "Journal of Neural Engineering",

      str_detect(
        Journal,
        regex("frontiers in human neuroscience", ignore_case = TRUE)
      ) ~ "Frontiers in Human Neuroscience",

      str_detect(
        Journal,
        regex("frontiers in neuroscience", ignore_case = TRUE)
      ) ~ "Frontiers in Neuroscience",

      str_detect(
        Journal,
        regex("scientific reports", ignore_case = TRUE)
      ) ~ "Scientific Reports",

      str_detect(
        Journal,
        regex("brain-computer interfaces", ignore_case = TRUE)
      ) ~ "Brain-Computer Interfaces",

      TRUE ~ Journal
    )
  )

# -----------------------------
# 4. Count publications by journal
# -----------------------------

journal_counts <- all_journals %>%
  count(Journal, name = "Articles") %>%
  arrange(desc(Articles), Journal) %>%
  mutate(
    Rank = row_number(),
    Cumulative_Articles = cumsum(Articles),
    Total_Articles = sum(Articles)
  )

# -----------------------------
# 5. Assign Bradford zones
# -----------------------------

total_articles <- sum(journal_counts$Articles)
zone_size <- total_articles / 3

journal_counts <- journal_counts %>%
  mutate(
    Bradford_Zone = case_when(
      Cumulative_Articles <= zone_size ~ "Core Zone",
      Cumulative_Articles <= 2 * zone_size ~ "Zone 2",
      TRUE ~ "Zone 3"
    ),
    Bradford_Zone = factor(
      Bradford_Zone,
      levels = c("Core Zone", "Zone 2", "Zone 3")
    )
  )

# Optional summary table
zone_summary <- journal_counts %>%
  group_by(Bradford_Zone) %>%
  summarise(
    Number_of_Journals = n(),
    Number_of_Articles = sum(Articles),
    .groups = "drop"
  )

print(journal_counts)
print(zone_summary)

# Save the analysis tables
write.csv(
  journal_counts,
  "updated_bradford_journal_counts.csv",
  row.names = FALSE
)

write.csv(
  zone_summary,
  "updated_bradford_zone_summary.csv",
  row.names = FALSE
)

# -----------------------------
# 6. Create the final Bradford bar graph
# -----------------------------

zone_colors <- c(
  "Core Zone" = "#0B2A5B",
  "Zone 2" = "#2F7FC1",
  "Zone 3" = "#6FB0DF"
)

bradford_plot <- ggplot(
  journal_counts,
  aes(
    x = Rank,
    y = Articles,
    fill = Bradford_Zone
  )
) +
  geom_col(
    width = 0.86,
    color = NA
  ) +
  scale_fill_manual(
    values = zone_colors,
    breaks = c("Core Zone", "Zone 2", "Zone 3")
  ) +
  scale_x_continuous(
    breaks = journal_counts$Rank,
    labels = NULL,
    expand = expansion(mult = c(0.002, 0.002))
  ) +
  scale_y_continuous(
    breaks = seq(
      0,
      ceiling(max(journal_counts$Articles) / 5) * 5,
      by = 5
    ),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(
    title = "Bradford's Law of Scattering",
    subtitle = "Core journals identified from combined WoS and Scopus dataset",
    x = "Journals ranked by publication frequency",
    y = "Number of Publications",
    fill = "Bradford Zone"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    # Title and subtitle spacing
    plot.title = element_text(
      size = 18,
      face = "bold",
      hjust = 0,
      margin = margin(b = 8)
    ),
    plot.subtitle = element_text(
      size = 11.5,
      hjust = 0,
      margin = margin(b = 14)
    ),

    # Axis titles
    axis.title.x = element_text(
      size = 11,
      face = "bold",
      margin = margin(t = 14)
    ),
    axis.title.y = element_text(
      size = 11,
      face = "bold",
      margin = margin(r = 10)
    ),

    # Axis text
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(size = 10),

    # Gridlines
    panel.grid.major.x = element_line(
      color = "grey85",
      linewidth = 0.35,
      linetype = "dotted"
    ),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(
      color = "grey85",
      linewidth = 0.45,
      linetype = "dotted"
    ),
    panel.grid.minor.y = element_blank(),

    # Remove unnecessary borders
    panel.border = element_blank(),

    # Legend formatting
    legend.position = "right",
    legend.title = element_text(
      size = 11,
      face = "bold"
    ),
    legend.text = element_text(size = 10),

    # Extra top space prevents title overlap
    plot.margin = margin(
      t = 18,
      r = 20,
      b = 12,
      l = 12
    )
  )

print(bradford_plot)

# -----------------------------
# 7. Export the graph
# -----------------------------

ggsave(
  filename = "updated_bradford_bar_graph_fixed_title_1000dpi.png",
  plot = bradford_plot,
  width = 9.2,
  height = 5.8,
  units = "in",
  dpi = 1000,
  bg = "white"
)

ggsave(
  filename = "updated_bradford_bar_graph_fixed_title.pdf",
  plot = bradford_plot,
  width = 9.2,
  height = 5.8,
  units = "in",
  bg = "white"
)
