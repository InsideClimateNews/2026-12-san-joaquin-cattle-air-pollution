# How often are dairies inspected, and do they meet the 15-month standard?
# Input: District Dairy Inspections.xlsx (first sheet)
# Columns: FID, Facility Name, Facility Address 1/2, City, County, Date, Item

# Set working directory to the folder containing this script
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# Load required packages
library(tidyverse)
library(janitor)
library(readxl)

files <- list.files("data", full.names = TRUE)
# [1] "data/enforcement/District Dairy Inspections.xlsx"
# [2] "data/enforcement/NOV Report Dairies.pdf"

# ---- Settings ----------------------------------------------------------------
in_file         <- files[1]
standard_months <- 15                      # target interval between inspections
window_start    <- as_date("2011-01-01")   # see "Data coverage by year"
include_startup <- FALSE                   # TRUE also counts STARTUP visits as inspections
min_gap_days    <- 0                       # > 0 drops visits this soon after the previous one (follow-ups)
stale_years     <- 5                       # not inspected for this long = possibly closed

ink <- "#3b6ea5"   # single series colour
ref <- "#444444"   # reference line

# ---- Load & clean ------------------------------------------------------------
raw <- read_excel(in_file, sheet = 1) %>%
  clean_names() %>%   # fid, facility_name, facility_address_1/2, city, county, date, item
  mutate(date = as_date(date))

data_end <- max(raw$date)   # last date in the file, used as "now"

# How often does a STARTUP share a date with an INSPECTION?
startup_overlap <- function(d) {
  d %>%
    filter(item == "STARTUP") %>%
    mutate(coincides = paste(fid, date) %in%
             paste(raw$fid[raw$item == "INSPECTION"], raw$date[raw$item == "INSPECTION"])) %>%
    count(coincides)
}
startup_overlap(raw)

items_kept <- if (include_startup) c("INSPECTION", "STARTUP") else "INSPECTION"

# One row per facility: its most recent name, city and county.
# (Spelling differences across records would otherwise split a facility in two.)
raw %>%
  distinct(fid, facility_name, city, county) %>%
  count(fid) %>%
  filter(n > 1) %>%
  nrow() %>%
  str_glue(" facilities have more than one name/city/county spelling\n\n") %>% cat()

facility_info <- raw %>%
  arrange(fid, desc(date)) %>%
  distinct(fid, .keep_all = TRUE) %>%
  select(fid, facility_name, city, county)

# One visit per facility per day (the file has exact duplicate rows,
# and a STARTUP often shares a date with an INSPECTION)
visits_all <- raw %>%
  filter(item %in% items_kept) %>%
  distinct(fid, date) %>%
  arrange(fid, date)

# ---- Data coverage by year (justifies window_start) ---------------------------
per_year <- visits_all %>%
  group_by(year = year(date)) %>%
  summarise(inspections = n(), facilities = n_distinct(fid), .groups = "drop")
write_csv(per_year, "processed_data/inspections_per_year.csv")
print(per_year, n = Inf)
# # A tibble: 25 × 3
# year inspections facilities
# <dbl>       <int>      <int>
# 1  2002           1          1
# 2  2003           1          1
# 3  2004           1          1
# 4  2005          14         14
# 5  2006         171        167
# 6  2007         312        303
# 7  2008         441        427
# 8  2009         478        474
# 9  2010          66         66
# 10  2011         504        500
# 11  2012         522        519
# 12  2013         541        536
# 13  2014         507        502
# 14  2015         402        402
# 15  2016         449        447
# 16  2017         446        444
# 17  2018         333        332
# 18  2019         429        428
# 19  2020         393        392
# 20  2021         357        356
# 21  2022         443        442
# 22  2023         398        397
# 23  2024         338        338
# 24  2025         444        443
# 25  2026         358        356

# Records are sparse before 2006, and 2010 has only 66 inspections against 300-540 in
# the years either side. Intervals spanning 2010 would look artificially long, so visits
# (not intervals) are filtered to 2011 onwards: no interval starts before 2011.

p_coverage <- per_year %>%
  ggplot(aes(year, inspections)) +
  geom_col(aes(fill = year >= year(window_start)), width = 0.8) +
  geom_vline(xintercept = year(window_start) - 0.5, colour = ref, linetype = "dashed") +
  annotate("text", x = year(window_start) - 0.3, y = Inf, vjust = 1.5, hjust = 0,
           label = str_glue("Analysis starts {year(window_start)}"), colour = ref, size = 3.5) +
  scale_fill_manual(values = c(`TRUE` = ink, `FALSE` = "grey75"), guide = "none") +
  labs(x = NULL, y = "Inspections recorded",
       title = "Dairy inspections recorded per year",
       subtitle = str_glue("Few records before 2006 and only {per_year$inspections[per_year$year == 2010]} ",
                           "in 2010, so the analysis uses {year(window_start)} onwards")) +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())
ggsave("charts/inspections_per_year.png", p_coverage, width = 8, height = 4.5, dpi = 150)

# ---- Apply the window --------------------------------------------------------
startup_overlap(filter(raw, date >= window_start))

visits <- visits_all %>%
  filter(date >= window_start) %>%
  group_by(fid) %>%
  mutate(days_since_prev = as.numeric(date - lag(date))) %>%
  ungroup()

# Short gaps: follow-up visits count as complete, on-time intervals
visits %>%
  filter(!is.na(days_since_prev)) %>%
  count(gap = cut(days_since_prev, c(0, 30, 60, 90, Inf), right = FALSE,
                  labels = c("<30 days", "30-59", "60-89", "90+")))
# A tibble: 3 × 2
# gap          n
# <fct>    <int>
# 1 <30 days    15
# 2 60-89        5
# 3 90+       5627

if (min_gap_days > 0) {
  visits <- visits %>% filter(is.na(days_since_prev) | days_since_prev >= min_gap_days)
}

visits <- visits %>%
  select(fid, date) %>%
  left_join(facility_info, by = "fid")

facilities   <- facility_info %>% semi_join(visits, by = "fid")
period_label <- str_glue("{year(window_start)} to {format(data_end, '%B %Y')}")

stopifnot(nrow(facilities) == n_distinct(visits$fid))

str_glue(
  "Unique facility-visits: {nrow(visits)}
   Facilities:             {nrow(facilities)}
   Date range:             {min(visits$date)} to {data_end}\n\n"
) %>% cat()
# Unique facility-visits: 6864
# Facilities:             1217
# Date range:             2011-01-26 to 2026-10-28

# ---- Intervals: completed and still open ---------------------------------------
# Completed: between consecutive inspections.
# Open: from each facility's last inspection to the end of the data. If its deadline
# has passed, it is a late interval in progress and must count, or recent years
# (and the headline) look better than they were.
completed <- visits %>%
  group_by(fid) %>%
  mutate(prev_date = lag(date)) %>%
  ungroup() %>%
  filter(!is.na(prev_date)) %>%
  mutate(open = FALSE)

open_now <- visits %>%
  group_by(fid) %>%
  slice_max(date, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(prev_date = date, date = as_date(NA), open = TRUE)

intervals <- bind_rows(completed, open_now) %>%
  mutate(
    end_date     = coalesce(date, data_end),
    due_date     = prev_date %m+% months(standard_months),
    # calendar months, so the same 15-month line as `late`
    gap_months   = time_length(interval(prev_date, end_date), "month"),
    late         = end_date > due_date,
    year_late    = end_date > due_date %m+% months(12),   # more than a year past the deadline
    days_overdue = pmax(as.numeric(end_date - due_date), 0),
    due_year     = year(due_date)
  ) %>%
  filter(due_date <= data_end)   # only deadlines that have already passed

gaps <- intervals %>% filter(!open)   # completed intervals only (for gap lengths)

# Check: histogram side of the line agrees with `late` (want no off-diagonal rows)
count(gaps, right_of_line = gap_months > standard_months, late)

# ---- Per-facility summary ----------------------------------------------------
per_facility <- visits %>%
  group_by(fid) %>%
  summarise(
    n_inspections    = n(),
    first_inspection = min(date),
    last_inspection  = max(date),
    .groups = "drop"
  ) %>%
  left_join(
    intervals %>%
      group_by(fid) %>%
      summarise(
        n_intervals        = sum(!open),                 # completed
        n_late             = sum(late),                  # incl. an overdue open interval
        pct_on_time        = round(100 * mean(!late), 1),
        median_gap_months  = round(median(gap_months[!open]), 1),
        mean_gap_months    = round(mean(gap_months[!open]), 1),
        longest_gap_months = round(max(gap_months), 1),  # incl. open gap so far
        .groups = "drop"
      ),
    by = "fid"
  ) %>%
  mutate(
    across(c(n_intervals, n_late), ~ replace_na(.x, 0L)),
    years_on_record      = as.numeric(data_end - first_inspection) / 365.25,
    # rate measured to the end of the data, so long-unvisited sites aren't flattered
    inspections_per_year = round(n_inspections / pmax(years_on_record, 1), 2),
    years_on_record      = round(years_on_record, 2),
    next_due             = last_inspection %m+% months(standard_months),
    overdue_now          = next_due < data_end,
    months_overdue_now   = round(pmax(as.numeric(data_end - next_due), 0) / (365.25 / 12), 1),
    stale                = last_inspection < data_end - years(stale_years)   # possibly closed
  ) %>%
  left_join(facilities, ., by = "fid") %>%
  arrange(pct_on_time, desc(months_overdue_now))

write_csv(per_facility, "processed_data/inspection_frequency_by_facility.csv")

# ---- Headline numbers --------------------------------------------------------
multi <- per_facility %>% filter(n_inspections >= 2)

str_glue(
  "===== 15-month target: deadlines {period_label} =====
   Completed intervals:                  {nrow(gaps)}
     late:                               {round(100 * mean(gaps$late), 1)}%
   Plus open intervals already overdue:  {sum(intervals$open)}
     late, incl. open intervals:         {round(100 * mean(intervals$late), 1)}%
   Median gap (completed):               {round(median(gaps$gap_months), 1)} months
   Median time overdue (completed late): {round(median(gaps$days_overdue[gaps$late]) / (365.25 / 12), 1)} months

   Facilities with 2+ inspections:       {nrow(multi)}
     never late (incl. open):            {sum(multi$n_late == 0)}
     late on half or more intervals:     {sum(multi$pct_on_time <= 50, na.rm = TRUE)}
   Facilities with only 1 inspection:    {sum(per_facility$n_inspections == 1)}
   Overdue now (as of {data_end}):     {sum(per_facility$overdue_now)} of {nrow(per_facility)}
     excl. not inspected in {stale_years}+ years:  {sum(per_facility$overdue_now & !per_facility$stale)} of {sum(!per_facility$stale)}
     (the data has no active/closed flag)\n\n"
) %>% cat()
# ===== 15-month target: deadlines 2011 to October 2026 =====
#   Completed intervals:                  5639
# late:                               87.6%
# Plus open intervals already overdue:  656
# late, incl. open intervals:         88.9%
# Median gap (completed):               18.2 months
# Median time overdue (completed late): 4.2 months
# 
# Facilities with 2+ inspections:       1089
# never late (incl. open):            0
# late on half or more intervals:     1087
# Facilities with only 1 inspection:    128
# Overdue now (as of 2026-10-28):     656 of 1217
# excl. not inspected in 5+ years:  392 of 953
# (the data has no active/closed flag)

# How late were the late inspections? (completed intervals)
gaps %>%
  filter(late) %>%
  count(late_by = cut(days_overdue / (365.25 / 12), c(0, 1, 3, 6, 12, Inf),
                      labels = c("<1 month", "1-3", "3-6", "6-12", "12+ months"))) %>%
  mutate(pct_of_all_intervals = round(100 * n / nrow(gaps), 1)) %>%
  print()

# More than a year past the deadline (completed intervals)
gaps %>%
  summarise(intervals     = n(),
            pct_year_late = round(100 * mean(year_late), 1),            # of all completed intervals
            pct_of_late   = round(100 * sum(year_late) / sum(late), 1), # of late intervals
            n_late        = sum(late),
            n_year_late   = sum(year_late))
# # A tibble: 1 × 5
# intervals pct_year_late pct_of_late n_late n_year_late
# <int>         <dbl>       <dbl>  <int>       <int>
#   1      5639          24.3        27.7   4942        1368

gaps %>%
  group_by(fid) %>%
  summarise(any_year_late = any(year_late)) %>%
  summarise(facilities         = n(),
            with_year_late     = sum(any_year_late),
            pct_with_year_late = round(100 * mean(any_year_late), 1)) 
# # A tibble: 1 × 3
# facilities with_year_late pct_with_year_late
# <int>          <int>              <dbl>
#   1       1089            775               71.2

# How long have overdue facilities been overdue? Long tails suggest closures.
per_facility %>%
  filter(overdue_now) %>%
  count(overdue_by = cut(months_overdue_now, c(-Inf, 6, 12, 24, 60, Inf),
                         labels = c("<6 months", "6-12", "12-24", "24-60", "60+")))
# A tibble: 5 × 2
# overdue_by     n
# <fct>      <int>
# 1 <6 months    120
# 2 6-12          31
# 3 12-24        117
# 4 24-60        179
# 5 60+          209

# ---- Distribution of gaps (completed intervals) ---------------------------------
gap_dist <- gaps %>%
  mutate(band = cut(gap_months,
                    breaks = c(0, 12, 15, 18, 24, 36, 60, Inf),
                    labels = c("<12", "12-15", "15-18", "18-24", "24-36", "36-60", "60+"))) %>%
  count(band, name = "intervals") %>%
  mutate(pct = round(100 * intervals / sum(intervals), 1),
         cumulative_pct = cumsum(pct))
print(gap_dist)
write_csv(gap_dist, "processed_data/gap_distribution.csv")

gaps %>%
  summarise(p10    = quantile(gap_months, .10),
            p25    = quantile(gap_months, .25),
            median = median(gap_months),
            p75    = quantile(gap_months, .75),
            p90    = quantile(gap_months, .90)) %>%
  mutate(across(everything(), ~ round(.x, 1)))
# # A tibble: 1 × 5
# p10   p25 median   p75   p90
# <dbl> <dbl>  <dbl> <dbl> <dbl>
#   1  14.9  15.8   18.2  26.3  49.8

# How sensitive is the on-time rate to where the line is drawn? (completed intervals)
tibble(threshold_months = c(12, 15, 16, 18, 24)) %>%
  mutate(pct_within = map_dbl(threshold_months, ~
                                round(100 * mean(gaps$date <= gaps$prev_date %m+% months(.x)), 1))) 
# A tibble: 5 × 2
# threshold_months pct_within
# <dbl>      <dbl>
# 1               12        1.8
# 2               15       12.4
# 3               16       27.3
# 4               18       48.2
# 5               24       71.4

# ---- By county ---------------------------------------------------------------
district <- "DISTRICT"

by_county <- intervals %>%
  bind_rows(mutate(intervals, county = district)) %>%
  group_by(county) %>%
  summarise(facilities_2plus_inspections = n_distinct(fid[!open]),
            intervals         = n(),
            pct_on_time       = round(100 * mean(!late), 1),              # incl. open
            median_gap_months = round(median(gap_months[!open]), 1),      # completed
            .groups = "drop") %>%
  left_join(
    per_facility %>%
      bind_rows(mutate(per_facility, county = district)) %>%
      group_by(county) %>%
      summarise(facilities = n(), .groups = "drop"),
    by = "county"
  ) %>%
  arrange(county == district, desc(pct_on_time))   # district row last

write_csv(by_county, "processed_data/by_county.csv")

# ---- By year -----------------------------------------------------------------
# On-time rate by the year the inspection fell due. Open overdue intervals are
# included, so recent years are not flattered by late visits that haven't happened yet.
by_year <- intervals %>%
  group_by(due_year) %>%
  summarise(intervals            = n(),
            open_overdue         = sum(open),
            pct_on_time          = round(100 * mean(!late), 1),
            pct_on_time_completed = round(100 * mean(!late[!open]), 1),
            .groups = "drop")
print(by_year, n = Inf)
# A tibble: 15 × 5
# due_year intervals open_overdue pct_on_time pct_on_time_completed
# <dbl>     <int>        <int>       <dbl>                 <dbl>
# 1     2012       423            5        19.9                  20.1
# 2     2013       424           21        12.7                  13.4
# 3     2014       546           32        12.6                  13.4
# 4     2015       548           25         9.7                  10.1
# 5     2016       417           19        11.8                  12.3
# 6     2017       488           16        11.7                  12.1
# 7     2018       443           23        10.6                  11.2
# 8     2019       297            9        14.5                  14.9
# 9     2020       460           24         3.5                   3.7
# 10     2021       378           46        10.3                  11.7
# 11     2022       320           41        16.6                  19  
# 12     2023       495           66        10.3                  11.9
# 13     2024       396           65         4.8                   5.7
# 14     2025       379          134         6.6                  10.2
# 15     2026       281          130        13.5                  25.2
write_csv(by_year, "processed_data/on_time_by_year.csv")

# ---- Plots -------------------------------------------------------------------
p_gaps <- gaps %>%
  mutate(gap_capped = pmin(gap_months, 72),
         status = case_when(year_late ~ "More than a year late",
                            late      ~ "Late by up to a year",
                            TRUE      ~ "On time"),
         status = factor(status, levels = c("On time", "Late by up to a year",
                                            "More than a year late"))) %>%
  ggplot(aes(gap_capped, fill = status)) +
  # right-closed bins: (14,15], (15,16] ... so bars right of each line are past it
  geom_histogram(binwidth = 1, boundary = 0, closed = "right",
                 colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = c(standard_months, standard_months + 12),
             colour = ref, linetype = "dashed") +
  annotate("text", x = standard_months + 1, y = Inf, vjust = 1.5, hjust = 0,
           label = "15-month target", colour = ref, size = 3.5) +
  # annotate("text", x = standard_months + 13, y = Inf, vjust = 1.5, hjust = 0,
  #          label = "1 year past target", colour = ref, size = 3.5) +
  scale_fill_manual(values = c("On time"               = "grey70",
                               "Late by up to a year"  = "#8fb0d6",
                               "More than a year late" = ink),
                    name = NULL) +
  scale_x_continuous(breaks = seq(0, 72, 12), labels = c(seq(0, 60, 12), "72+")) +
  labs(x = "Months between consecutive inspections", y = "Intervals",
       title = "Gaps between dairy inspections",
       subtitle = str_glue("{round(100 * mean(gaps$late), 1)}% of ",
                           "{format(nrow(gaps), big.mark = ',')} intervals from ",
                           "{period_label} exceeded 15 months; ",
                           "{round(100 * mean(gaps$year_late), 1)}% were more than a year late."),
       caption = "Completed intervals only. Gaps over 72 months grouped at 72.") +
  theme_minimal() +
  theme(legend.position = "top", legend.justification = "left",
        plot.caption = element_text(colour = "grey45", hjust = 0))
ggsave("charts/gap_distribution.png", p_gaps, width = 8, height = 4.5, dpi = 150)

p_facility <- multi %>%
  filter(!is.na(pct_on_time)) %>%
  ggplot(aes(pct_on_time)) +
  geom_histogram(binwidth = 10, boundary = 0, closed = "left", fill = ink, colour = "white") +
  scale_x_continuous(breaks = seq(0, 100, 10)) +
  labs(x = "% of a facility's inspection intervals within 15 months", y = "Facilities",
       title = "How consistently each dairy meets the 15-month standard",
       subtitle = str_glue("Facilities with 2+ inspections, {period_label}; ",
                           "includes intervals still open and overdue")) +
  theme_minimal()
ggsave("charts/facility_on_time_share.png", p_facility, width = 8, height = 4.5, dpi = 150)

p_year <- by_year %>%
  ggplot(aes(due_year, pct_on_time)) +
  geom_line(colour = ink, linewidth = 0.8) +
  geom_point(colour = ink, size = 2) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Year the inspection was due", y = "% inspected within 15 months",
       title = "On-time inspection rate by year",
       subtitle = "Includes intervals still open and overdue at the end of the data") +
  theme_minimal()
ggsave("charts/on_time_by_year.png", p_year, width = 8, height = 4.5, dpi = 150)

county_chart <- function(d, x, x_lab, title) {
  d %>%
    mutate(county = str_to_title(county) %>%
             fct_reorder({{ x }}) %>%
             fct_relevel(str_to_title(district), after = 0),
           is_district = county == str_to_title(district)) %>%
    ggplot(aes({{ x }}, county, fill = is_district)) +
    geom_col(width = 0.6, show.legend = FALSE) +
    scale_fill_manual(values = c(`FALSE` = ink, `TRUE` = "grey55")) +
    geom_text(aes(label = str_glue("{facilities_2plus_inspections} facilities")),
              hjust = -0.1, size = 3.2, colour = "grey30") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +   # room for labels
    labs(x = x_lab, y = NULL, title = title,
         subtitle = str_glue("Facilities with 2+ inspections, {period_label}")) +
    theme_minimal() +
    theme(panel.grid.minor.y = element_blank(),
          panel.grid.major.y = element_blank())
}

p_county <- county_chart(by_county, pct_on_time, "% of intervals within 15 months",
                         "On-time inspection rate by county")
ggsave("charts/on_time_by_county.png", p_county, width = 7, height = 4, dpi = 150)

p_county_median <- county_chart(by_county, median_gap_months, "Median interval (months)",
                                "Median interval between inspections by county")
ggsave("charts/median_interval_by_county.png", p_county_median, width = 7, height = 4, dpi = 150)

# How many inspections in this data since 2004?
raw %>%
  filter(item == "INSPECTION" & date >= "2004-01-01") %>%
  nrow()
# [1] 8604
