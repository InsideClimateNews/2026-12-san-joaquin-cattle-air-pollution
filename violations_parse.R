# Set working directory to the folder containing this script
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# required packages
library(pdftools)
library(tidyverse)

# target file
pdf_file <- list.files("data", pattern = ".pdf", full.names = TRUE)


# 1. Read all pages and join into one stream of lines ------------------------
lines <- pdf_text(pdf_file) |>
  paste(collapse = "\n") |>
  str_split("\n") |>
  unlist()

# 2. Drop the repeated page headers / footers so split entries rejoin ---------
lines <- lines[!str_detect(lines, "^\\s*(SJVAPCD\\s+NOV Report|NOV-NTC\\s+Action Type|All Regions\\s+Sorted By|Page \\d+ of \\d+)")]

# 3. Cut the stream into entries: "Source:" ... "Penalty Paid" ---------------
starts <- which(str_detect(lines, "^Source:"))
ends   <- which(str_detect(lines, "Penalty Paid:"))
stopifnot(length(starts) == length(ends), all(ends > starts))

blocks <- map2(starts, ends, \(s, e) lines[s:e])

# Helper: value after a label, up to the next run of 2+ spaces or line end
grab <- function(txt, label) {
  v <- str_match(txt, paste0(label, "[ \\t]*:?[ \\t]*([^\\n]*?)(?:[ \\t]{2,}|\\n|$)"))[, 2] |>
    na.omit() |> first() |> str_squish()
  # blank field: the "value" is empty or is actually the next label
  if (length(v) == 0 || is.na(v) || v == "" || str_detect(v, ":$")) NA_character_ else v
}

# Right-hand column labels (used to separate the left column text)
right_labels <- "\\s{2,}(Facility ID|Notice of Violation #|Violation Issued|Violation Discovered|Pollutants):.*$"

parse_entry <- function(b) {
  all_txt <- paste(b, collapse = "\n")
  
  # Name / address block: left column from the Source line down to Rule/Reg.
  rule_i  <- which(str_detect(b, "^Rule/Reg\\.:"))[1]
  left    <- str_remove(b[1:(rule_i - 1)], right_labels) |> str_squish()
  left[1] <- str_remove(left[1], "^Source:\\s*")
  left    <- left[left != ""]
  
  # Violation description: lines between its label and "Compliance Achieved"
  d_start <- which(str_detect(b, "^Violation Description:"))[1]
  d_end   <- which(str_detect(b, "^Compliance Achieved:"))[1]
  desc    <- b[(d_start + 1):(d_end - 1)] |> str_squish()
  desc    <- paste(desc[desc != ""], collapse = " ")
  
  last <- b[length(b)]   # "Mutual Settlement  Case Number: ...  Penalty Paid: ..."
  
  tibble(
    source_name          = left[1],
    address              = if (length(left) > 2) paste(left[2:(length(left) - 1)], collapse = ", ") else NA_character_,
    city                 = if (length(left) > 1) left[length(left)] else NA_character_,
    facility_id          = grab(all_txt, "Facility ID"),
    nov_number           = grab(all_txt, "Notice of Violation #"),
    violation_issued     = grab(all_txt, "Violation Issued"),
    violation_discovered = grab(all_txt, "Violation Discovered"),
    rule_reg             = grab(b[rule_i], "Rule/Reg\\."),
    pollutants           = grab(b[rule_i], "Pollutants"),
    description          = na_if(desc, ""),
    compliance_achieved  = grab(all_txt, "Compliance Achieved"),
    verification_method  = grab(all_txt, "Verification Method\\(s\\)"),
    settlement_date      = grab(b[str_detect(b, "^Date\\s*:")], "Date"),
    action_type          = str_squish(str_extract(last, "^.*?(?=\\s{2,}Case Number)")),
    case_number          = grab(last, "Case Number"),
    penalty_paid_raw     = grab(last, "Penalty Paid")
  )
}

violations <- map_dfr(blocks, parse_entry) |>
  mutate(
    across(c(violation_issued, violation_discovered, compliance_achieved),
           \(x) as.Date(x, format = "%m/%d/%y")),
    settlement_date = as.Date(settlement_date, format = "%m/%d/%Y"),
    penalty_paid    = as.numeric(str_remove_all(penalty_paid_raw, "[$, ]"))
  ) |>
  select(-penalty_paid_raw) |>
  # Clean-up: ZIP into its own column, drop "CA" from city, all text uppercase
  mutate(
    zip  = str_extract(city, "\\d{5,}(-\\d{4})?$"),
    city = city |>
      str_remove("\\s*\\d{5,}(-\\d{4})?$") |>
      str_remove("\\s+CA$") |>
      str_squish(),
    across(where(is.character), str_to_upper)
  ) |>
  relocate(zip, .after = city)

# 4. Checks ------------------------------------------------------------------
nrow(violations)                       # expect 889
colSums(is.na(violations))

# 1. Read all pages and join into one stream of lines ------------------------
lines <- pdf_text(pdf_file) |>
  paste(collapse = "\n") |>
  str_split("\n") |>
  unlist()

# 2. Drop the repeated page headers / footers so split entries rejoin ---------
lines <- lines[!str_detect(lines, "^\\s*(SJVAPCD\\s+NOV Report|NOV-NTC\\s+Action Type|All Regions\\s+Sorted By|Page \\d+ of \\d+)")]

# 3. Cut the stream into entries: "Source:" ... "Penalty Paid" ---------------
starts <- which(str_detect(lines, "^Source:"))
ends   <- which(str_detect(lines, "Penalty Paid:"))
stopifnot(length(starts) == length(ends), all(ends > starts))

blocks <- map2(starts, ends, \(s, e) lines[s:e])

# Helper: value after a label, up to the next run of 2+ spaces or line end
grab <- function(txt, label) {
  v <- str_match(txt, paste0(label, "[ \\t]*:?[ \\t]*([^\\n]*?)(?:[ \\t]{2,}|\\n|$)"))[, 2] |>
    na.omit() |> first() |> str_squish()
  # blank field: the "value" is empty or is actually the next label
  if (length(v) == 0 || is.na(v) || v == "" || str_detect(v, ":$")) NA_character_ else v
}

# Right-hand column labels (used to separate the left column text)
right_labels <- "\\s{2,}(Facility ID|Notice of Violation #|Violation Issued|Violation Discovered|Pollutants):.*$"

parse_entry <- function(b) {
  all_txt <- paste(b, collapse = "\n")
  
  # Name / address block: left column from the Source line down to Rule/Reg.
  rule_i  <- which(str_detect(b, "^Rule/Reg\\.:"))[1]
  left    <- str_remove(b[1:(rule_i - 1)], right_labels) |> str_squish()
  left[1] <- str_remove(left[1], "^Source:\\s*")
  left    <- left[left != ""]
  
  # Violation description: lines between its label and "Compliance Achieved"
  d_start <- which(str_detect(b, "^Violation Description:"))[1]
  d_end   <- which(str_detect(b, "^Compliance Achieved:"))[1]
  desc    <- b[(d_start + 1):(d_end - 1)] |> str_squish()
  desc    <- paste(desc[desc != ""], collapse = " ")
  
  last <- b[length(b)]   # "Mutual Settlement  Case Number: ...  Penalty Paid: ..."
  
  tibble(
    source_name          = left[1],
    address              = if (length(left) > 2) paste(left[2:(length(left) - 1)], collapse = ", ") else NA_character_,
    city                 = if (length(left) > 1) left[length(left)] else NA_character_,
    facility_id          = grab(all_txt, "Facility ID"),
    nov_number           = grab(all_txt, "Notice of Violation #"),
    violation_issued     = grab(all_txt, "Violation Issued"),
    violation_discovered = grab(all_txt, "Violation Discovered"),
    rule_reg             = grab(b[rule_i], "Rule/Reg\\."),
    pollutants           = grab(b[rule_i], "Pollutants"),
    description          = na_if(desc, ""),
    compliance_achieved  = grab(all_txt, "Compliance Achieved"),
    verification_method  = grab(all_txt, "Verification Method\\(s\\)"),
    settlement_date      = grab(b[str_detect(b, "^Date\\s*:")], "Date"),
    action_type          = str_squish(str_extract(last, "^.*?(?=\\s{2,}Case Number)")),
    case_number          = grab(last, "Case Number"),
    penalty_paid_raw     = grab(last, "Penalty Paid")
  )
}

violations <- map_dfr(blocks, parse_entry) |>
  mutate(
    across(c(violation_issued, violation_discovered, compliance_achieved),
           \(x) as.Date(x, format = "%m/%d/%y")),
    settlement_date = as.Date(settlement_date, format = "%m/%d/%Y"),
    penalty_paid    = as.numeric(str_remove_all(penalty_paid_raw, "[$, ]"))
  ) |>
  select(-penalty_paid_raw) |>
  # Clean-up: ZIP into its own column, drop "CA" from city, all text uppercase
  mutate(
    zip  = str_extract(city, "\\d{5,}(-\\d{4})?$"),
    city = city |>
      str_remove("\\s*\\d{5,}(-\\d{4})?$") |>
      str_remove("\\s+CA$") |>
      str_squish(),
    across(where(is.character), str_to_upper)
  ) |>
  relocate(zip, .after = city)

# 4. Checks ------------------------------------------------------------------
nrow(violations)                       # expect 889
colSums(is.na(violations))
# source_name              address                 city                  zip          facility_id 
# 0                    0                    0                   58                    0 
# nov_number     violation_issued violation_discovered             rule_reg           pollutants 
# 0                    0                    5                    0                  858 
# description  compliance_achieved  verification_method      settlement_date          action_type 
# 0                   40                   35                    0                    0 
# case_number         penalty_paid 
# 36                   69 
summary(violations$penalty_paid)
# Min. 1st Qu.  Median    Mean 3rd Qu.    Max.    NA's 
# 34     500     900    2140    1600  197360      69 

write_csv(violations, "processed_data/violations.csv", na = "")

