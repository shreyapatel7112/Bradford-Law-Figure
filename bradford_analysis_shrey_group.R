# Install/load packages
packages <- c("readxl","dplyr","stringr","ggplot2")
(pkg  packages){
  (!require(pkg, character.only = TRUE)){
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Read datasets
wos <- read_excel("WOS sheet - 5_22_26.xlsx")
scopus <- read_excel("Scopus Data Extraction - 5_23_26.xlsx")

# Extract, combine, and clean journal names
all_journals <- bind_rows(
  wos %>% select(Journal = `Source Title`),
  scopus %>% select(Journal = `Source title`)
) %>%
  filter(!is.na(Journal), Journal != "") %>%
  mutate(
    Journal = str_squish(Journal),
    Journal = str_to_title(Journal),
    Journal = case_when(
      str_detect(Journal, regex("journal of neural engineering", ignore_case = TRUE)) ~ "Journal of Neural Engineering",
      str_detect(Journal, regex("frontiers in human neuroscience", ignore_case = TRUE)) ~ "Frontiers in Human Neuroscience",
      str_detect(Journal, regex("frontiers in neuroscience", ignore_case = TRUE)) ~ "Frontiers in Neuroscience",
      str_detect(Journal, regex("scientific reports", ignore_case = TRUE)) ~ "Scientific Reports",
      str_detect(Journal, regex("brain-computer interfaces", ignore_case = TRUE)) ~ "Brain-Computer Interfaces",
      TRUE ~ Journal
    )
  )

# Count publications and assign Bradford zones
journal_counts <- all_journals %>%
  count(Journal, name = "Articles") %>%
  arrange(desc(Articles), Journal) %>%
  mutate(
    Rank = row_number(),
    Cumulative = cumsum(Articles)
  )

zone_size <- sum(journal_counts$Articles) / 3

journal_counts <- journal_counts %>%
  mutate(
    Bradford_Zone = case_when(
      Cumulative <= zone_size ~ "Core Zone",
      Cumulative <= 2 * zone_size ~ "Zone 2",
      TRUE ~ "Zone 3"
    )
  )

# Create screenshot-style bar chart
bradford_bar_plot <- ggplot(
  journal_counts,
  aes(x = Rank, y = Articles, fill = Bradford_Zone)
) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = c(
    "Core Zone" = "#08306B",
    "Zone 2" = "#2171B5",
    "Zone 3" = "#6BAED6"
  )) +
  labs(
    title = "Bradford's Law of Scattering",
    subtitle = "Core journals identified from combined WoS and Scopus dataset",
    x = "Journals ranked by publication frequency",
    y = "Number of Publications",
    fill = "Bradford Zone"
  ) +
  theme_minimal(base_family = "sans") +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(size = 12),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10)
  )

print(bradford_bar_plot)

# Save screenshot-style figure at 1000 DPI
ggsave(
  filename = "Bradford_Law_Bar_Chart_1000DPI.png",
  plot = bradford_bar_plot,
  width = 9,
  height = 6,
  units = "in",
  dpi = 1000
)

cat("Done! Saved as Bradford_Law_Bar_Chart_1000DPI.png in:\n")
getwd()
