# Who supports Ukraine, and how?
# Run Rscript analysis.R from the project root.
# Commitments and allocations overlap. Always filter by measure before summing.
# The project snapshot contains repeated package IDs across months.
library(tidyverse)
library(ggrepel)

# Shared palette and plot theme
cream <- "#F6F3EC"
green <- "#8FBF9F"
blue <- "#6F8F9B"
plum <- "#76516B"


theme_project <- theme_minimal(base_size = 15) +
  theme(
    plot.title.position = "plot",
    text = element_text(face = "bold", colour = "#253B45"),
    axis.text = element_text(size = 14, face = "bold", colour = "#253B45"),
    axis.title = element_text(size = 15, face = "bold"),
    plot.title = element_text(size = 18, face = "bold"),
    plot.subtitle = element_text(size = 14, face = "bold"),
    plot.caption = element_text(size = 12, face = "bold"),
    legend.text = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    strip.text = element_text(size = 14, face = "bold"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 14, 10, 10)
  )

# Load the clean dataset and create a separate dataframe for allocations only
kiel_full <- read_csv("data/aid.csv", show_col_types = FALSE)

alloc <- kiel_full %>%
  filter(measure == "Allocation")

# This table gives us an overview of the total commitments and allocations
# The value of -62.0 in min_mln reflects the corrections recorded in the data set.
desc_table <- kiel_full %>%
  group_by(measure) %>%
  summarize(
    records    = n(),
    donors     = n_distinct(donor),
    total_bn   = sum(value_eur, na.rm = TRUE) / 1e9,
    mean_mln   = mean(value_eur, na.rm = TRUE) / 1e6,
    median_mln = median(value_eur, na.rm = TRUE) / 1e6,
    min_mln    = min(value_eur, na.rm = TRUE) / 1e6,
    max_mln    = max(value_eur, na.rm = TRUE) / 1e6
  )

desc_table

# Grouping by donor_group adds a little bit more context already about how aid is distributed
desc_table2 <- kiel_full %>%
  group_by(donor_group, measure) %>%
  summarize(
    records    = n(),
    donors     = n_distinct(donor),
    total_bn   = sum(value_eur, na.rm = TRUE) / 1e9,
    mean_mln   = mean(value_eur, na.rm = TRUE) / 1e6,
    median_mln = median(value_eur, na.rm = TRUE) / 1e6,
    min_mln    = min(value_eur, na.rm = TRUE) / 1e6,
    max_mln    = max(value_eur, na.rm = TRUE) / 1e6
  ) %>%
  arrange(donor_group, measure)

desc_table2

# Top 5 donors by total allocations

top5 <- alloc %>%
  group_by(donor, donor_group) %>%
  summarize(total_bn = sum(value_eur, na.rm = TRUE) / 1e9, .groups = "drop") %>%
  slice_max(total_bn, n = 5) %>%
  mutate(donor = fct_reorder(donor, total_bn))

slide_top5 <- ggplot(top5, aes(x = total_bn, y = donor, fill = donor_group)) +
  geom_col(colour = blue, width = 0.6) +
  geom_text(aes(label = round(total_bn, 1)), hjust = -0.2, size = 5, fontface = "bold") +
  scale_fill_manual(
    values = c(
      "EU countries" = green,
      "EU institutions" = plum,
      "Other NATO countries" = blue,
      "Other countries" = cream
    )
  ) +
  scale_y_discrete(labels = function(x) recode(x, "EU (Commission and Council)" = "EU Commission\nand Council")) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.17))) +
  labs(
    title = "Top 5 donors by total allocations",
    x = "Total allocated (EUR billions)",
    y = NULL,
    fill = NULL,
    caption = "Source: Kiel Ukraine Support Tracker. Allocations only, current prices."
  ) +
  theme_project +
  theme(legend.position = "top")

#Absolute Aid (€ bn) vs. Economic Effort (% of 2022 GDP) — Dumbbell Chart
#Compares donor rankings by raw euro volume vs. share of their economy, EU institutions
#are excluded because they do not have a national GDP

slide4_all <- alloc %>%
  filter(donor_group != "EU institutions") %>%
  group_by(donor, donor_group) %>%
  summarize(
    total_bn = sum(value_eur, na.rm = TRUE) / 1e9,
    gdp_bn   = first(gdp_2022_eur_bn),
    .groups  = "drop"
  ) %>%
  mutate(
    pct_gdp  = (total_bn / gdp_bn) * 100,
    rank_abs = min_rank(desc(total_bn)),
    rank_gdp = min_rank(desc(pct_gdp))
  ) %>%
  arrange(rank_gdp) %>%
  mutate( col_panel = if_else(row_number() <= ceiling(n() / 2),
                              sprintf("Ranks 1–%d by GDP share", ceiling(n()/2)),
                              sprintf("Ranks %d–%d by GDP share", ceiling(n()/2)+1, n())),
          donor = fct_reorder(donor, -rank_gdp)
  )


p_slide4_all <- ggplot(slide4_all, aes(y = donor)) +
  geom_segment(aes(x = rank_abs, xend = rank_gdp, yend = donor),
               color = "grey75", linewidth = 1) +
  geom_point(aes(x = rank_abs, color = "Absolute Aid (€ bn)"), size = 2.8) +
  geom_point(aes(x = rank_gdp, color = "% of 2022 GDP"), size = 2.8) +
  facet_wrap(~ col_panel, scales = "free_y", ncol = 2) +
  scale_x_reverse(breaks = c(1, 10, 20, 30, nrow(slide4_all))) +
  scale_color_manual(values = c("Absolute Aid (€ bn)" = blue, "% of 2022 GDP" = plum)) +
  labs(
    title = sprintf("Donor rankings across %d countries", nrow(slide4_all)),
    subtitle = "Donor rank by total allocations (€ bn) vs. share of 2022 GDP (1 = highest)",
    x = "Donor Rank (1 = Highest)",
    y = NULL,
    color = "Metric",
    caption = "Source: Kiel Ukraine Support Tracker (Allocations only, excl. EU institutions)"
  ) +
  theme_project +
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 13),
    strip.text = element_text(face = "bold")
  )

#Aid Mix Across All 43 Donors — 100% Stacked Bar Chart
#composition of allocated aid (Military, Financial, Humanitarian)
#for every single donor in the dataset, ordered by total EUR volume.

slide5_all <- alloc %>%
  group_by(donor, aid_type_general) %>%
  summarize(amount_bn = sum(value_eur, na.rm = TRUE) / 1e9, .groups = "drop") %>%
  group_by(donor) %>%
  mutate(total_donor_bn = sum(amount_bn)) %>%
  ungroup() %>%
  mutate(
    donor_rank = dense_rank(desc(total_donor_bn)),
    col_panel  = if_else(donor_rank <= 22,
                         "Top 22 donors by volume",
                         "Donors 23–43 by volume"),
    col_panel = fct_relevel(col_panel, "Top 22 donors by volume"),
    donor = fct_reorder(donor, total_donor_bn)
  )

# Build the stacked horizontal bar chart
p_slide5_all <- ggplot(slide5_all, aes(x = amount_bn, y = donor, fill = aid_type_general)) +
  geom_col(position = "fill", width = 0.75) +
  facet_wrap(~ col_panel, scales = "free_y", ncol = 2) +
  scale_y_discrete(labels = function(x) recode(x, "EU (Commission and Council)" = "EC & Council", "European Investment Bank" = "EIB")) +
  scale_x_continuous(labels = scales::percent_format()) +
  scale_fill_manual(breaks = c("Military", "Humanitarian", "Financial"), values = c(
    "Military"     = green,
    "Financial"    = blue,
    "Humanitarian" = plum
  )) +
  labs(
    title = "Aid Mix Across All 43 Donors",
    subtitle = "Composition of allocated aid by category (ordered by total € volume)",
    x = "Share of Donor's Total Allocations",
    y = NULL,
    fill = "Aid Category",
    caption = "EC = European Commission. EIB = European Investment Bank. Source: Kiel Ukraine Support Tracker."
  ) +
  theme_project +
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 13),
    strip.text = element_text(face = "bold")
  )

# ============================================================
# How has support changed, and how much did donors deliver?
# ============================================================

# cumulative allocations by donor group

monthly <- alloc %>%
  filter(!is.na(year_month), !is.na(value_eur)) %>%
  group_by(year_month, donor_group) %>%
  summarize(month_bn = sum(value_eur) / 1e9) %>%
  ungroup()

# Use the same months for all four groups.
timeline <- monthly %>%
  pivot_wider(names_from = donor_group, values_from = month_bn) %>%
  pivot_longer(
    cols = -year_month,
    names_to = "donor_group",
    values_to = "month_bn")

# A month with no recorded amount adds zero to the recorded total.
timeline$month_bn[is.na(timeline$month_bn)] <- 0

timeline <- timeline %>%
  arrange(donor_group, year_month) %>%
  group_by(donor_group) %>%
  mutate(total_bn = cumsum(month_bn)) %>%
  ungroup()

group_colours <- c("EU countries" = green, "EU institutions" = plum,
                   "Other NATO countries" = blue, "Other countries" = "#465B66")

slide6 <- ggplot(timeline, aes(x = year_month, y = total_bn)) +
  geom_line(aes(colour = donor_group), linewidth = 1.3) +
  scale_colour_manual(values = group_colours, breaks = names(group_colours), name = NULL) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_project +
  theme(legend.position = "top") +
  labs(
    title = "Cumulative allocations to Ukraine",
    x = "Announcement month",
    y = "Total allocated (EUR billions)",
    caption = "Source: Kiel Ukraine Support Tracker, current prices."
  )

# promised and delivered amounts for commitments with both values

tracked <- kiel_full %>%
  filter(
    measure == "Commitment",
    !is.na(value_eur),
    !is.na(delivered_eur)
  ) %>%
  mutate(
    promised_bn = value_eur / 1e9,
    delivered_bn = delivered_eur / 1e9
  ) %>%
  arrange(promised_bn)

# Label each commitment with its donor and announcement month.
tracked$commitment <- factor(
  tracked$package_id,
  levels = c(
    "CAM11_C1", "CAM11_C2", "FRM3_C1", "FRM15_C1", "DEM1_C1",
    "LUM14_C1", "UKH32_C1", "UKM10_C1", "UKM10_C2", "USM1_C1"
  ),
  labels = c(
    "Canada, Mar 2022", "Canada, Apr 2022",
    "France, Oct 2022", "France, Feb 2024",
    "Germany, Apr 2022", "Luxembourg, Apr 2025",
    "UK, Jul 2025", "UK, May 2022", "UK, Jun 2022",
    "US, Mar 2022"
  )
)

# Keep the commitments in order of promised amount.
tracked$commitment <- factor(tracked$commitment, levels = tracked$commitment)

slide7 <- ggplot(tracked, aes(y = commitment)) +
  geom_col(
    aes(x = promised_bn, fill = "Promised"),
    width = 0.36, just = 0
  ) +
  geom_col(
    aes(x = delivered_bn, fill = "Delivered"),
    width = 0.36, just = 1
  ) +
  scale_fill_manual(values = c(Delivered = plum, Promised = green)) +
  labs(
    title = "Promises with a recorded delivery value",
    x = "Amount (EUR billions)",
    y = "Donor and announcement month",
    fill = NULL
  ) +
  theme_project +
  theme(legend.position = "top")

# Geographic Proximity to Russia vs. Aid Effort — Scatterplot

slide8_data <- kiel_full %>%
  filter(measure == "Allocation", donor_group != "EU institutions") %>%
  group_by(donor, donor_group) %>%
  summarize(
    total_bn = sum(value_eur, na.rm = TRUE) / 1e9,
    pct_gdp  = (total_bn / first(gdp_2022_eur_bn)) * 100,
    dist_km  = first(dist_moscow_km),
    .groups  = "drop"
  )

# Label selected donors
show_names <- c("Denmark", "Estonia", "Lithuania", "Poland", "Germany",
                "United Kingdom", "United States", "Canada", "Japan", "Australia")

p_slide8 <- ggplot(slide8_data, aes(x = dist_km, y = pct_gdp)) +
  geom_smooth(method = "lm", se = FALSE, color = "grey60", linetype = "dashed") +
  geom_point(aes(fill = donor_group, size = total_bn), shape = 21, color = "white", alpha = 0.9) +
  geom_label_repel(
    aes(label = ifelse(donor %in% show_names, donor, "")),
    label.size = NA, colour = "#253B45", label.padding = unit(0.09, "lines"),
    size = 5, fontface = "bold", min.segment.length = 0, segment.color = "grey60",
    seed = 42, point.padding = 0.4, nudge_y = 0.22, box.padding = 0.55,
    max.overlaps = Inf
  ) +
  scale_x_log10(labels = scales::comma_format(suffix = " km")) +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  coord_cartesian(ylim = c(0, 3.3)) +
  scale_fill_manual(values = c("EU countries" = green, "Other countries" = blue, "Other NATO countries" = plum)) +
  guides(fill = guide_legend(override.aes = list(size = 6))) +
  scale_size_continuous(range = c(3, 12), guide = "none") +
  labs(
    title = "Distance to Moscow and relative aid effort",
    subtitle = "Bubble size represents total allocations in euros",
    x = "Distance from Capital to Moscow (log scale)",
    y = "Allocated Aid (% of 2022 GDP)",
    fill = NULL,
    caption = "Source: Kiel Ukraine Support Tracker (Allocations only, excl. EU institutions)"
  ) +
  theme_project +
  theme(legend.position = "top", panel.grid.minor = element_blank())

# how do package sizes compare across donor groups?

packages <- alloc %>%
  group_by(donor_group, package_id) %>%
  summarize(value_mln = sum(value_eur) / 1000000) %>%
  ungroup() %>%
  filter(!is.na(value_mln), value_mln > 0)

packages$group_label <- packages$donor_group
packages$group_label[packages$donor_group == "Other NATO countries"] <- "Other NATO\ncountries"

# Rank packages from smallest to largest across all four groups.
packages$percentile <- 100 * (rank(packages$value_mln) - 1) / (nrow(packages) - 1)

# Keep the median of each group in EUR millions for the labels.
medians <- packages %>%
  group_by(group_label) %>%
  summarize(median_mln = round(median(value_mln), 1))

slide9 <- ggplot(packages, aes(x = group_label, y = percentile)) +
  geom_boxplot(
    data = filter(packages, donor_group == "EU countries"),
    fill = green
  ) +
  geom_boxplot(
    data = filter(packages, donor_group == "EU institutions"),
    fill = plum
  ) +
  geom_boxplot(
    data = filter(packages, donor_group == "Other NATO countries"),
    fill = blue
  ) +
  geom_boxplot(
    data = filter(packages, donor_group == "Other countries"),
    fill = cream
  ) +
  geom_text(
    data = medians,
    aes(y = 106, label = median_mln),
    size = 5.5, fontface = "bold"
  ) +
  labs(
    title = "EU institutions have the largest median package",
    subtitle = "Numbers above the boxes show median package values in EUR millions.",
    x = "Donor group",
    y = "Package size percentile among all donors",
    caption = "Each box spans the middle 50% of its group. Percentiles use all positive packages."
  ) +
  theme_project

# Median package value in EUR millions for each donor group
packages %>%
  group_by(donor_group) %>%
  summarize(
    packages = n(),
    median_mln = median(value_mln)
  )

# the two largest monthly increases on the cumulative timeline

peaks <- timeline %>%
  arrange(desc(month_bn)) %>%
  head(2)

peaks$label <- round(peaks$month_bn, 1)

slide10 <- slide6 +
  geom_point(data = peaks, size = 2) +
  geom_text(
    data = peaks,
    aes(label = label),
    vjust = -1.3, size = 5.5, fontface = "bold"
  ) +
  labs(
    title = "Largest monthly increases in allocations",
    subtitle = "Dots mark the two largest increases in a single month (EUR billions)."
  )

# Check the supplied snapshot before exporting figures.
stopifnot(
  nrow(kiel_full) == 3348, nrow(alloc) == 3035,
  n_distinct(alloc$donor) == 43, nrow(slide4_all) == 41,
  sum(is.na(alloc$year_month)) == 28,
  nrow(tracked) == 10, !anyNA(tracked$commitment),
  round(sum(alloc$value_eur, na.rm = TRUE) / 1e9, 3) == 399.655,
  all(peaks$label == c(20.4, 10.9))
)

# Export in presentation order. The cover counts as page 1.
plots <- list(
  "08-top-donors" = slide_top5, "09-rankings" = p_slide4_all,
  "10-distance" = p_slide8, "11-aid-mix" = p_slide5_all,
  "13-timeline" = slide6, "14-peaks" = slide10,
  "15-delivery" = slide7, "16-package-size" = slide9
)
dir.create("figures", showWarnings = FALSE)
for (name in names(plots)) {
  ggsave(file.path("figures", paste0(name, ".png")), plot = plots[[name]],
         width = 11, height = 8.8, dpi = 200, bg = "white")
}
