# 04_timing.R ------------------------------------------------------------------
# Exploratory: WHEN do China, Iran and North Korea shift?
# Net score per 3-month bin counted from 24 February 2021 (24 Feb-23 May,
# 24 May-23 Aug, 24 Aug-23 Nov, 24 Nov-23 Feb), so every bin is complete and
# four bins nest inside each 12-month period (build-up, war years 1-3).
# Same rules as the main measure: root events, any number of sources.
# Descriptive only: no new test, no new query.
# Reads data/raw, writes output/timing_quarterly.csv/.png
# -----------------------------------------------------------------------------
library(dplyr)
library(purrr)
library(ggplot2)
source("R/functions.R")

files <- list.files("data/raw", pattern = "^counts_.*\\.rds$", full.names = TRUE)

# 16 bins of 3 months from 24 Feb 2021 to 23 Feb 2025 (17 start dates incl. the end)
bin_starts <- seq(as.Date("2021-02-24"), by = "3 months", length.out = 17)
year_names <- c("Build-up", "Y1", "Y2", "Y3")
bin_labels <- paste(rep(year_names, each = 4), paste0("Q", 1:4))   # "Build-up Q1" ... "Y3 Q4"

q <- map_dfr(files, readRDS) |>
  mutate(speaker = recode_country(speaker), target = recode_country(target)) |>
  filter(speaker %in% c("CHN", "IRN", "PRK"), root_event) |>      # same rule as main measure
  mutate(type = map_type(event_code),
         date = as.Date(as.character(sqldate), "%Y%m%d")) |>
  filter(type %in% c("supportive", "appeal", "critical"),
         date >= as.Date("2021-02-24"), date <= as.Date("2025-02-23")) |>
  mutate(bin = findInterval(date, bin_starts)) |>                 # 1..16
  group_by(speaker, target, bin) |>
  summarise(n = sum(n_events),
            supportive = sum(n_events[type == "supportive"]),
            appeal     = sum(n_events[type == "appeal"]),
            critical   = sum(n_events[type == "critical"]),
            .groups = "drop") |>
  mutate(quarter     = bin_starts[bin],                           # first day of the bin
         quarter_end = bin_starts[bin + 1] - 1,                   # last day of the bin
         bin_label   = factor(bin_labels[bin], levels = bin_labels),
         net = (supportive - critical) / n,
         appeal_share = appeal / n,
         country = recode(speaker, CHN = "China", IRN = "Iran", PRK = "North Korea"),
         target  = recode(target, RUS = "toward Russia", UKR = "toward Ukraine")) |>
  select(speaker, country, target, bin, bin_label, quarter, quarter_end,
         n, supportive, appeal, critical, net, appeal_share)


# x axis: one tick per bin, labelled "Y1 Q1" etc.; dashed lines at each 24 February
p <- ggplot(q, aes(quarter, net)) +
  geom_vline(xintercept = bin_starts[c(5, 9, 13)], colour = "grey80", linetype = "dashed") +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_line(colour = "grey40") +
  geom_point(aes(size = n, alpha = n >= 10)) +          # faint = fewer than 10 statements
  facet_grid(country ~ target) +
  scale_x_date(breaks = bin_starts[1:16], labels = bin_labels,
               limits = c(bin_starts[1], bin_starts[17] - 1)) +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.3), guide = "none") +
  scale_size_area(max_size = 4) +
  coord_cartesian(ylim = c(-1, 1)) +
  labs(x = NULL, y = "Net score (3-month bin)", size = "Typed statements",
       caption = paste("3-month bins counted from 24 February 2021 (Q1 = 24 Feb-23 May, Q2 = 24 May-23 Aug,",
                       "Q3 = 24 Aug-23 Nov, Q4 = 24 Nov-23 Feb); dashed lines: start of war years 1-3.",
                       "\nFaint points: fewer than 10 statements.")) +
  theme_minimal(base_size = 10) +
  theme(plot.caption = element_text(hjust = 0),
        axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7))

dir.create("output", showWarnings = FALSE)
readr::write_csv(q, "output/timing_quarterly.csv")
ggsave("output/timing_quarterly.png", p, width = 9, height = 7.5, dpi = 200)
print(p)
print(q |> filter(target == "toward Russia") |>
        select(country, bin_label, quarter, quarter_end, n, net, appeal_share), n = Inf)
