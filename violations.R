# Dairy NOVs: how many inspected facilities had an NOV citing a Regulation IV rule
# (Prohibitions, rules 4001-4999), how many of those cited Rule 4550 or 4570,
# and how many were about actual air pollution rather than paperwork or permitting.
#
# Rules come only from the district's citations. Whether an NOV is substantive is
# decided here from the rules cited and the violation description.

# Set working directory to the folder containing this script
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# Load required packages
library(tidyverse)
library(readxl)

# ---- Settings ----------------------------------------------------------------
nov_file        <- "processed_data/violations.csv"
inspection_file <- "data/District Dairy Inspections.xlsx"
window_start    <- as_date("2011-01-01")   # same window as the inspection analysis

# ---- Inspected facilities -----------------------------------------------------
inspections <- read_excel(inspection_file, sheet = 1) %>%
  rename(fid = FID, date = Date, item = Item) %>%
  mutate(date = as_date(date))

data_end <- max(inspections$date)

inspected <- inspections %>%
  filter(item == "INSPECTION", date >= window_start) %>%
  distinct(fid)

# ---- Rules that make an NOV substantive on their own ----------------------------
# Open burning: 4103 Open Burning; 4901 Wood Burning Fireplaces and Heaters;
#   93113 (17 CCR) outdoor residential waste burning; 41852 (Health & Safety Code)
#   agricultural burning without a permit
rules_burn <- c("4103", "4901", "93113", "41852")
# Fugitive dust (Regulation VIII): 8011 General Requirements; 8021 Construction,
#   Demolition, Excavation, Extraction and Other Earthmoving
rules_dust <- c("8011", "8021")

# ---- Classification patterns ---------------------------------------------------
# Built by reading every NOV from 2011 on; corrections for cases the patterns get
# wrong are in `overrides` below.
rx <- function(...) regex(paste(..., sep = "|"), ignore_case = TRUE)

# Substantive: emissions above a limit, missing or failed control equipment, more
# operation than permitted, a required physical practice not carried out, or burning
pat_substantive <- rx(
  # emissions and opacity
  "opacity", "visible emissions", "visible dust", "emissions? limit", "emissions greater",
  "emissions below", "exceeding emissions",
  # engines run more than permitted, or non-compliant engines
  "exceed[a-z]*[^.]{0,60}hour", "hour[^.]{0,20}limit", "hours in \\d{4} \\(limit",
  "non-emergency application", "tier \"?[012]\"?\\b", "tier 1 or 2", "non-complian",
  "certified tier 4 engine by", "tier 4 ice by", "failure to retrofit", "repower",
  "install(ing)? emissions control", "add emissions", "full compliance",
  "hour meter or catalyst", "has leaks", "leak-free", "leak free",
  "crankcase", "\\bpcv\\b", "exhaust impeded", "vertically", "aerators",
  # gasoline vapor controls
  "submerged", "drop tube", "fill pipe", "fill tube", "standing loss", "face plate", "torn",
  "poppet", "failed hirt", "vapor recovery (system|equipment)", "no phase i",
  "does not have phase 1", "install an arb certified",
  # uncertified combustion equipment
  "not certified", "un-certified", "uncertified", "non-certified", "certification requirements",
  # dairy practices (Rule 4570 / permit conditions)
  "cover (all )?silage", "silage piles? (is )?uncovered", "not completely covered",
  "uncovered silage", "exposed surface area", "option 1 for management", "weatherproof",
  "steam-flaked", "remove solids", "maintain (the )?lagoon ph", "lagoon ph limit",
  "ph between", "cover dry manure", "windbreak",
  # burning
  "\\bburn(ing|ed|s)?\\b", "\\bfire\\b", "smoldering")

# Dairy practices whose failure counts as substantive (Rule 4570 mitigation and
# dairy permit conditions such as windbreaks and lagoon aerators)
pat_dairy_practice <- rx("silage", "\\bph\\b", "grain", "steam-flaked", "remove solids",
                         "dry manure", "aerators", "windbreak")

# Herd size: more animals than permitted, or a herd expanded without approval.
# Kept as a separate flag (herd_size), not part of `substantive`: more animals
# means more emissions, but the notice records a permitting breach, not a measured
# or observed emission. Check the matches with the herd-size list further down.
pat_herd <- rx("\\bherd", "cow limit", "support stock",
               "(milk|milking|mature|dry|lactating) cows",
               "number of (cows|cattle|animals|head|heifers|calves|milk cows)",
               "head of (cattle|cows|calves|heifers|stock)",
               "animal (count|numbers?|limit)",
               "(cows|cattle|animals|heifers|calves|head) (than|in excess|above|over) ",
               "\\d[\\d,]* (head|cows|milk cows|heifers|calves)\\b",
               "dairy expansion", "expan(ded|ding|sion of) (the |its )?dairy")

# Paperwork that would otherwise match permit words: fees and suspended permits,
# CMP plans, reports, notifications
pat_admin_first <- rx("suspended", "fees", "source test (report|results)", "deviation report",
                      "\\brrm\\b", "title v renewal", "asbestos", "\\bcmpp?\\b",
                      "conservation management")

# Permitting, strong signals: operating or building without approval, or beyond
# permitted capacity
pat_permit_strong <- rx(
  "without (\\w+ ){0,3}(permit|authori|atc|pto|applying|obtaining|submitting|prior|first)",
  "prior to", "\\bbefore\\b", "no permit", "permits? required", "unpermitted",
  "not have a (district )?permit", "exceed", "cow limit", "herd", "support stock",
  "denied atc", "convert", "transfer", "inappropriate permit", "with a dairy permit",
  "does not (reflect|include)", "different from the one", "horsepower rating",
  "excess of permitted", "with out (a )?(district )?permit", "fail\\w* to obtain")

# Records, monitoring, testing and reporting
pat_admin <- rx("record", "measure", "document", "hour meter", "time meter", "\\btest",
                "tun(e|ed|ing|ings)\\b", "monitor", "report", "checklist", "inspection",
                "\\blog\\b", "provide")

# Permitting, weaker signals: late or missing applications and unapproved changes
pat_permit_weak <- rx("apply", "application", "authority to constr", "\\batc\\b",
                      "equipment description", "permit description", "composting", "modif",
                      "install", "construct", "relocat", "replac", "\\bpeer\\b",
                      "registration", "permit-exempt", "throughput", "contrary to permit",
                      "permit states")

# Corrections for NOVs the patterns get wrong
overrides <- tribble(
  ~nov_number, ~nature,                                               ~reason,
  "40882",     "Unpermitted equipment, changes or late applications", "Suspended permits, also 2 unpermitted ag pumps",
  "5007269",   "Unpermitted equipment, changes or late applications", "Suspended permits, also 2 unpermitted ag pumps",
  "5014348",   "Unpermitted equipment, changes or late applications", "Engine not on permit (description mentions a retrofit)",
  "5007632",   "Unclear",                                             "Cites ATC conditions #6 and #13 only",
  "41752",     "Unpermitted equipment, changes or late applications", "Late ATC to meet Rule 4320 NOx limit"
)

# ---- NOVs: rules cited and classification ----------------------------------------
# Regulation IV rules are four-digit numbers starting with 4 (4001-4999).
# State codes such as 41852 (Health & Safety Code) or 93113 (17 CCR) are not.
has_rule <- function(rules, r) map_lgl(rules, ~ any(.x %in% r))

nov <- read_csv(nov_file, col_types = cols(.default = "c")) %>%
  rename(fid = facility_id, violation = description) %>%
  mutate(issued    = as_date(violation_issued),
         violation = str_squish(violation),
         # for matching only: "rich burn"/"lean burn" describe engines, not burning
         v_match   = str_remove_all(violation, regex("(rich|lean)[- ]burn", ignore_case = TRUE)),
         rules     = str_split(rule_reg, ",\\s*") %>% map(str_trim)) %>%
  filter(issued >= window_start, issued <= data_end) %>%
  mutate(
    reg_iv_rules = map_chr(rules, ~ str_c(str_subset(.x, "^4\\d{3}$"), collapse = ", ")),
    reg_iv       = reg_iv_rules != "",
    rule_4550    = has_rule(rules, "4550"),
    rule_4570    = has_rule(rules, "4570"),
    nature = case_when(
      str_detect(v_match, pat_substantive) |
        has_rule(rules, rules_burn) |
        has_rule(rules, rules_dust)              ~ "Emissions or control failure",
      str_detect(v_match, pat_admin_first)       ~ "Records, plans, reporting or monitoring",
      str_detect(v_match, pat_permit_strong)     ~ "Unpermitted equipment, changes or late applications",
      str_detect(v_match, pat_admin)             ~ "Records, plans, reporting or monitoring",
      str_detect(v_match, pat_permit_weak)       ~ "Unpermitted equipment, changes or late applications",
      TRUE                                       ~ "Unclear")
  ) %>%
  rows_update(select(overrides, nov_number, nature), by = "nov_number", unmatched = "ignore") %>%
  mutate(
    substantive        = nature == "Emissions or control failure",
    substantive_dairy  = substantive & str_detect(v_match, pat_dairy_practice),
    # Separate flag: herd larger than permitted, or expanded without approval
    herd_size          = str_detect(v_match, pat_herd),
    # Substantive, counting herd-size violations as substantive too
    substantive_or_herd = substantive | herd_size,
    inspected_facility = fid %in% inspected$fid
  ) %>%
  select(issued, nov_number, case_number, fid, source_name, rule_reg, reg_iv_rules,
         reg_iv, rule_4550, rule_4570, nature, substantive, substantive_dairy,
         herd_size, substantive_or_herd,
         inspected_facility, verification_method, penalty_paid, violation) %>%
  arrange(issued)

stopifnot(!anyDuplicated(nov$nov_number))

# Herd-size NOVs, to check the pattern by hand (also saved below)
nov %>%
  filter(herd_size) %>%
  count(nature, substantive, rule_4570) %>%
  print()
# # A tibble: 2 × 4
# nature                                              substantive rule_4570     n
# <chr>                                               <lgl>       <lgl>     <int>
# 1 Unpermitted equipment, changes or late applications FALSE       FALSE        19
# 2 Unpermitted equipment, changes or late applications FALSE       TRUE         10

nov %>%
  filter(herd_size) %>%
  select(issued, nov_number, fid, rule_reg, nature, violation) %>%
  mutate(violation = str_trunc(violation, 110)) %>%
  print(n = Inf, width = Inf)
# 1 OPERATING A CONFINED-ANIMAL FEEDING OPERATION WITHOUT A VALID PERMIT TO OPERATE. NUMBER OF …
# 2 FACILITY ADDED 200 CALF HUTCHES PRIOR TO APPLYING TO MODIFY COW HOUSING PERMIT. FACILITY IS…
# 3 AS OF 12/15/07, DAIRY OPERATIONS EXCEEDING 1,000 MILK COWS ARE REQUIRED TO HAVE PERMITS. TH…
# 4 FACILITY EXCEEDED THE NUMBER OF MILK AND MATURE COWS LISTED IN THE PERMIT DESCRIPTION.      
# 5 PERMITTEE COMMENCED CONSTRUCTION ON PROJECT #1132026 TO EXPAND THE DAIRY WITH THE ADDITION …
# 6 PERMITTEE IS IN VIOLATION OF EXCEEDING THE PERMITTED NUMBER OF 3656 MILK COWS AT THIS FACIL…
# 7 FAILURE TO COMPLY WITH THE EQUIPMENT DESCRIPTION EXCEEDING THE SUPPORT STOCK LIMIT OF HEIFE…
# 8 1) FAILURE TO SUBMIT AN AUTHORITY TO CONSTRUCT (ATC) APPLICATION FOR PHASE II MITIGATION ME…
# 9 FAILURE TO COMPLY WITH THE EQUIPMENT DESCRIPTION EXCEEDING THE SUPPORT STOCK LIMIT OF HEIFE…
# 10 FAILURE TO COMPLY WITH PERMITS TO OPERATE S-6053-1-2 AND -2-2 EXCEEDING THE MILKING COW LIM…
# 11 FAILURE TO COMPLY WITH THE LIMIT ON THE EQUIPMENT DESCRIPTION OF PERMIT TO OPERATED S-7257-…
# 12 THE FACILITY INCREASED ITS HERD SIZE WITHOUT FIRST OBTAINING A FINALIZED AUTHORITY TO CONST…
# 13 CURRENT PERMIT DOES NOT INCLUDE SUPPORT STOCK AS PART OF COW HOUSING. AT TIME OF INSPECTION…
# 14 FAILURE TO OBTAIN AN AUTHORITY TO CONSTRUCT PRIOR TO INCREASING THE SUPPORT STOCK.          
# 15 THE FACILITY INCREASED ITS HERD SIZE WITHOUT FIRST OBTAINING A FINALIZED AUTHORITY TO CONST…
# 16 THE NUMBER OF CATTLE HOUSED AT THE FACILITY EXCEEDED THE PERMIT LIMIT                       
# 17 NUMBER OF COWS EXCEEDED PERMIT LIMIT.                                                       
# 18 FAILURE TO SUBMIT AN AUTHORITY TO CONSTRUCT APPLICATION FOR THE NEW ANIMAL HOUSING CONSTRUC…
# 19 FAILURE TO COMPLY WITH THE EQUIPMENT DESCRIPTION EXCEEDING THE SUPPORT STOCK LIMIT OF HEIFE…
# 20 FAILURE TO SUBMIT AN AUTHORITY TO CONSTRUCT APPLICATION FOR THE NEW ANIMAL HOUSING (FREESTA…
# 21 THE FACILITY BUILT CORRALS AND INCREASED HERD CAPACITY AND POPULATION BEFORE OBTAINING A FI…
# 22 EXCEEDED THE PERMITTED NUMBER OF TOTAL SUPPORT STOCK.                                       
# 23 FAILURE TO FILE FOR AND RECEIVE AN AUTHORITY TO CONSTRUCT PERMIT TO INCORPORATE THE APPLICA…
# 24 PERMITTEE EXCEEDED THE MAXIMUM NUMBER OF ANIMALS AT THE FACILITY IN EACH PRODUCTION STAGE (…
# 25 INCREASED CATTLE HOUSING CAPACITY AND HERD SIZE WITHOUT FIRST OBTAINING A FINALIZED AUTHORI…
# 26 FACILITY INSTALLED A FREESTALL BARN AND MILK PARLOR PRIOR TO OBTAINING AN AUTHORITY TO CONS…
# 27 OPERATING IN EXCESS OF PERMITTED HERD SIZE PRIOR TO OBTAINING A FINALIZED ATC.              
# 28 FACILITY FAILED TO OBTAIN AN AUTHORITY TO CONSTRUCT FROM THE DISTRICT PRIOR TO COMMENCING C…
# 29 FAILING TO OBTAIN AN AUTHORITY TO CONSTRUCT BEFORE BUILDING ADDITIONAL SUPPORT STOCK CORRAL

# ---- Facility counts ----------------------------------------------------------------
# One row per facility; each flag is TRUE if ANY of its NOVs meet it.
# The "substantive" flags require the same NOV to be both substantive and to cite
# the rule (a facility with a substantive engine NOV and a paperwork 4570 NOV does
# not count as a substantive 4570 facility).
#
# Two sets of facilities:
#   inspected: the 2011+ inspected facilities (including those with no NOV)
#   all:       inspected facilities plus any other facility with an NOV in the window
all_fids <- bind_rows(inspected, distinct(nov, fid)) %>% distinct(fid)

fac <- nov %>%
  group_by(fid) %>%
  summarise(source_name               = first(source_name),
            novs                      = n(),
            any_nov                   = TRUE,
            any_reg_iv                = any(reg_iv),
            any_4550                  = any(rule_4550),
            any_4570                  = any(rule_4570),
            any_4550_4570             = any(rule_4550 | rule_4570),
            any_substantive           = any(substantive),
            any_reg_iv_substantive    = any(reg_iv & substantive),
            any_4550_4570_substantive = any((rule_4550 | rule_4570) & substantive),
            any_substantive_dairy     = any(substantive_dairy),
            any_herd_size             = any(herd_size),
            any_substantive_or_herd   = any(substantive_or_herd),
            any_4550_4570_substantive_or_herd = any((rule_4550 | rule_4570) & substantive) | any(herd_size),
            any_dairy_or_herd         = any(substantive_dairy | herd_size),
            .groups = "drop") %>%
  right_join(all_fids, by = "fid") %>%
  mutate(novs               = replace_na(novs, 0L),
         across(starts_with("any_"), ~ replace_na(.x, FALSE)),
         inspected_facility = fid %in% inspected$fid,
         .after = source_name) %>%
  arrange(fid)

# All percentages are of the facilities in the set being reported
report <- function(f, label) {
  n <- nrow(f)
  p <- function(x) str_glue("{sum(x)} ({round(100 * sum(x) / n, 1)}%)")
  str_glue(
    "===== {label}, NOVs issued {window_start} to {data_end} =====
     Facilities:                                       {n}
     With any NOV:                                     {p(f$any_nov)}
       with a substantive NOV (any rule):              {p(f$any_substantive)}
     With an NOV citing a Regulation IV rule:          {p(f$any_reg_iv)}
       with a substantive Regulation IV NOV:           {p(f$any_reg_iv_substantive)}
     With an NOV citing Rule 4550:                     {p(f$any_4550)}
     With an NOV citing Rule 4570:                     {p(f$any_4570)}
     With an NOV citing either:                        {p(f$any_4550_4570)}
       with a substantive 4550/4570 NOV:               {p(f$any_4550_4570_substantive)}
     With a substantive dairy-practice NOV (any rule): {p(f$any_substantive_dairy)}
     --- counting herd-size violations as substantive ---
     With a herd-size NOV (any rule):                  {p(f$any_herd_size)}
     With a substantive or herd-size NOV (any rule):   {p(f$any_substantive_or_herd)}
     With a substantive 4550/4570 NOV or a herd-size NOV:
                                                       {p(f$any_4550_4570_substantive_or_herd)}
     With a substantive dairy-practice or herd-size NOV:
                                                       {p(f$any_dairy_or_herd)}\n\n"
  ) %>% cat()
}

report(filter(fac, inspected_facility), "Inspected facilities")
# ===== Inspected facilities, NOVs issued 2011-01-01 to 2026-10-28 =====
#   Facilities:                                       1217
# With any NOV:                                     367 (30.2%)
# with a substantive NOV (any rule):              130 (10.7%)
# With an NOV citing a Regulation IV rule:          205 (16.8%)
# with a substantive Regulation IV NOV:           113 (9.3%)
# With an NOV citing Rule 4550:                     4 (0.3%)
# With an NOV citing Rule 4570:                     70 (5.8%)
# With an NOV citing either:                        73 (6%)
# with a substantive 4550/4570 NOV:               21 (1.7%)
# With a substantive dairy-practice NOV (any rule): 23 (1.9%)
# --- counting herd-size violations as substantive ---
#   With a herd-size NOV (any rule):                  28 (2.3%)
# With a substantive or herd-size NOV (any rule):   153 (12.6%)
# With a substantive 4550/4570 NOV or a herd-size NOV:
#   47 (3.9%)
# With a substantive dairy-practice or herd-size NOV:
#   49 (4%)

report(fac, "All facilities (inspected, or with an NOV)")
# ===== All facilities (inspected, or with an NOV), NOVs issued 2011-01-01 to 2026-10-28 =====
#   Facilities:                                       1223
# With any NOV:                                     373 (30.5%)
# with a substantive NOV (any rule):              131 (10.7%)
# With an NOV citing a Regulation IV rule:          210 (17.2%)
# with a substantive Regulation IV NOV:           114 (9.3%)
# With an NOV citing Rule 4550:                     5 (0.4%)
# With an NOV citing Rule 4570:                     71 (5.8%)
# With an NOV citing either:                        75 (6.1%)
# with a substantive 4550/4570 NOV:               21 (1.7%)
# With a substantive dairy-practice NOV (any rule): 23 (1.9%)
# --- counting herd-size violations as substantive ---
#   With a herd-size NOV (any rule):                  28 (2.3%)
# With a substantive or herd-size NOV (any rule):   154 (12.6%)
# With a substantive 4550/4570 NOV or a herd-size NOV:
#   47 (3.8%)
# With a substantive dairy-practice or herd-size NOV:
#   49 (4%)

# ---- Save ----------------------------------------------------------------------------
# All NOVs in the window (all facilities), with rules, labels and verification method
write_csv(nov, "processed_data/nov_reg_iv.csv", na = "")

# Substantive NOVs citing a Regulation IV rule: all facilities, and inspected only
reg_iv_substantive <- nov %>% filter(reg_iv, substantive)
write_csv(reg_iv_substantive, "processed_data/nov_reg_iv_substantive_all.csv", na = "")
reg_iv_substantive %>%
  filter(inspected_facility) %>%
  write_csv("processed_data/nov_reg_iv_substantive_inspected.csv", na = "")

# Substantive NOVs citing Rule 4550 or 4570: all facilities, and inspected only
rule_4x_substantive <- nov %>% filter(rule_4550 | rule_4570, substantive)
write_csv(rule_4x_substantive, "processed_data/nov_4550_4570_substantive_all.csv", na = "")
rule_4x_substantive %>%
  filter(inspected_facility) %>%
  write_csv("processed_data/nov_4550_4570_substantive_inspected.csv", na = "")

# Herd-size NOVs: all facilities, and inspected only
herd_novs <- nov %>% filter(herd_size)
write_csv(herd_novs, "processed_data/nov_herd_size_all.csv", na = "")
herd_novs %>%
  filter(inspected_facility) %>%
  write_csv("processed_data/nov_herd_size_inspected.csv", na = "")

# One row per facility (inspected, or with an NOV) with all the flags above;
# filter on inspected_facility for the inspected set
write_csv(fac, "processed_data/facilities_reg_iv_flags.csv", na = "")

# ---- Supporting tables (inspected facilities, and all facilities) -------------------
supporting_tables <- function(d, label) {
  cat("\n=====", label, "=====\n")

  # Regulation IV rules cited: facilities and NOVs, split by substantive vs not
  d %>%
    filter(reg_iv) %>%
    separate_longer_delim(reg_iv_rules, ", ") %>%
    group_by(rule = reg_iv_rules) %>%
    summarise(facilities             = n_distinct(fid),
              facilities_substantive = n_distinct(fid[substantive]),
              novs                   = n(),
              novs_substantive       = sum(substantive),
              .groups = "drop") %>%
    arrange(desc(facilities)) %>%
    print(n = Inf)

  # Rule 4550/4570 NOVs by type of problem
  d %>%
    filter(rule_4550 | rule_4570) %>%
    count(nature, sort = TRUE) %>%
    print()

  # Verification method for Rule 4550/4570 NOVs
  d %>%
    filter(rule_4550 | rule_4570) %>%
    count(verification_method, substantive, sort = TRUE) %>%
    print(n = Inf)
}

supporting_tables(filter(nov, inspected_facility), "Inspected facilities")
# A tibble: 19 × 3
# verification_method                            substantive     n
# <chr>                                          <lgl>       <int>
# 1 RECORDS REVIEW                                 FALSE          25
# 2 PERMIT APPLICATION                             FALSE          22
# 3 RECORDS REVIEW                                 TRUE            7
# 4 OTHER                                          FALSE           6
# 5 NA                                             FALSE           4
# 6 INSPECTION                                     TRUE            3
# 7 PERMIT APPLICATION                             TRUE            3
# 8 NOT IN COMPLIANCE - NOV ISSUED                 FALSE           2
# 9 NOT IN COMPLIANCE - TRANSFER TO LEGAL          FALSE           2
# 10 OTHER                                          TRUE            2
# 11 OTHER, RECORDS REVIEW                          FALSE           2
# 12 NA                                             TRUE            2
# 13 INSPECTION, PERMIT APPLICATION                 FALSE           1
# 14 INSPECTION, PERMIT APPLICATION, RECORDS REVIEW FALSE           1
# 15 INSPECTION, RECORDS REVIEW                     FALSE           1
# 16 INSPECTION, RECORDS REVIEW                     TRUE            1
# 17 OTHER, RECORDS REVIEW                          TRUE            1
# 18 PERMIT APPLICATION, RECORDS REVIEW             TRUE            1
# 19 VISUAL EMISSIONS EVALUATION                    TRUE            1

supporting_tables(nov, "All facilities (inspected, or with an NOV)")
# # A tibble: 19 × 3
# verification_method                            substantive     n
# <chr>                                          <lgl>       <int>
# 1 RECORDS REVIEW                                 FALSE          25
# 2 PERMIT APPLICATION                             FALSE          22
# 3 OTHER                                          FALSE           8
# 4 RECORDS REVIEW                                 TRUE            7
# 5 NA                                             FALSE           4
# 6 INSPECTION                                     TRUE            3
# 7 PERMIT APPLICATION                             TRUE            3
# 8 NOT IN COMPLIANCE - NOV ISSUED                 FALSE           2
# 9 NOT IN COMPLIANCE - TRANSFER TO LEGAL          FALSE           2
# 10 OTHER                                          TRUE            2
# 11 OTHER, RECORDS REVIEW                          FALSE           2
# 12 NA                                             TRUE            2
# 13 INSPECTION, PERMIT APPLICATION                 FALSE           1
# 14 INSPECTION, PERMIT APPLICATION, RECORDS REVIEW FALSE           1
# 15 INSPECTION, RECORDS REVIEW                     FALSE           1
# 16 INSPECTION, RECORDS REVIEW                     TRUE            1
# 17 OTHER, RECORDS REVIEW                          TRUE            1
# 18 PERMIT APPLICATION, RECORDS REVIEW             TRUE            1
# 19 VISUAL EMISSIONS EVALUATION                    TRUE            1

# Facilities with NOVs that are not in the inspection data, to see what they are
fac %>%
  filter(!inspected_facility) %>%
  select(fid, source_name, novs, any_reg_iv, any_4550_4570, any_substantive) %>%
  print(n = Inf)
# # A tibble: 6 × 6
# fid    source_name            novs any_reg_iv any_4550_4570 any_substantive
# <chr>  <chr>                 <int> <lgl>      <lgl>         <lgl>          
# 1 C-3329 HARRIS FARMS, INC.        2 TRUE       FALSE         FALSE          
# 2 N-5778 LUIZ DAIRY                1 TRUE       FALSE         TRUE           
# 3 N-5936 DESIMAS BAIROS DAIRY      1 TRUE       TRUE          FALSE          
# 4 N-9029 VICTORIA ISLAND FARMS     1 TRUE       FALSE         FALSE          
# 5 S-7376 CARL BRASIL JR DAIRY      2 TRUE       TRUE          FALSE          
# 6 S-8380 M. P. FARIA AND SONS      1 FALSE      FALSE         FALSE   

# ---- Penalties for any group of NOVs, counting each case once -------------------------
# `keep` is a logical vector over nov rows: the NOVs whose penalties you want.
case_penalties <- function(keep) {
  d <- nov %>% mutate(in_group = keep)
  
  case_mix <- d %>%
    filter(!is.na(case_number)) %>%
    group_by(case_number) %>%
    summarise(case_novs = n(), case_all_in_group = all(in_group), .groups = "drop")
  
  d %>%
    filter(in_group) %>%
    mutate(penalty = parse_number(penalty_paid),
           case_id = coalesce(case_number, nov_number)) %>%   # no case number: count the NOV itself
    # keep every facility in the case before collapsing to one row per case
    # (e.g. case S16-0484 covers two Calftech facilities)
    group_by(case_id) %>%
    mutate(case_fids = str_c(sort(unique(fid)), collapse = ", ")) %>%
    ungroup() %>%
    distinct(case_id, .keep_all = TRUE) %>%
    left_join(case_mix, by = "case_number") %>%
    mutate(case_novs = replace_na(case_novs, 1L),
           penalty_covers_other_novs = !replace_na(case_all_in_group, TRUE))
}

penalty_summary <- function(d, label) {
  d %>%
    summarise(set                    = label,
              cases                  = n(),
              facilities             = n_distinct(unlist(str_split(case_fids, ", "))),
              cases_missing_penalty  = sum(is.na(penalty)),
              total_penalties        = sum(penalty, na.rm = TRUE),
              median_penalty         = median(penalty, na.rm = TRUE),
              max_penalty            = if (all(is.na(penalty))) NA_real_ else max(penalty, na.rm = TRUE),
              cases_with_other_novs  = sum(penalty_covers_other_novs),
              total_excl_mixed_cases = sum(penalty[!penalty_covers_other_novs], na.rm = TRUE))
}

groups <- list(
  # Substantive NOVs citing Rule 4550 or 4570
  "Substantive, Rule 4550 or 4570" = with(nov, substantive & (rule_4550 | rule_4570)),
  "Substantive, Rule 4550"         = with(nov, substantive & rule_4550),
  "Substantive, Rule 4570"         = with(nov, substantive & rule_4570),
  # Herd size, and herd size added to the substantive groups
  "Herd size"                                  = nov$herd_size,
  "Substantive Rule 4550/4570, or herd size"   = with(nov, (substantive & (rule_4550 | rule_4570)) | herd_size),
  "Substantive dairy practice, or herd size"   = with(nov, substantive_dairy | herd_size)
)

imap(groups, function(keep, name) {
  pen <- case_penalties(keep)
  bind_rows(
    penalty_summary(filter(pen, inspected_facility), "Inspected facilities"),
    penalty_summary(pen,                              "All facilities")
  ) %>%
    mutate(group = name, .before = 1)
}) %>%
  list_rbind() %>%
  print(width = Inf)

# # A tibble: 12 × 10
# group                                    set                  cases facilities cases_missing_penalty total_penalties median_penalty
# <chr>                                    <chr>                <int>      <int>                 <int>           <dbl>          <dbl>
#   1 Substantive, Rule 4550 or 4570           Inspected facilities    20         21                     2           13075            600
# 2 Substantive, Rule 4550 or 4570           All facilities          20         21                     2           13075            600
# 3 Substantive, Rule 4550                   Inspected facilities     0          0                     0               0             NA
# 4 Substantive, Rule 4550                   All facilities           0          0                     0               0             NA
# 5 Substantive, Rule 4570                   Inspected facilities    20         21                     2           13075            600
# 6 Substantive, Rule 4570                   All facilities          20         21                     2           13075            600
# 7 Herd size                                Inspected facilities    29         28                    11           16000            600
# 8 Herd size                                All facilities          29         28                    11           16000            600
# 9 Substantive Rule 4550/4570, or herd size Inspected facilities    49         47                    13           29075            600
# 10 Substantive Rule 4550/4570, or herd size All facilities          49         47                    13           29075            600
# 11 Substantive dairy practice, or herd size Inspected facilities    51         49                    15           27950            600
# 12 Substantive dairy practice, or herd size All facilities          51         49                    15           27950            600
# max_penalty cases_with_other_novs total_excl_mixed_cases
# <dbl>                 <int>                  <dbl>
#   1        2250                     0                  13075
# 2        2250                     0                  13075
# 3          NA                     0                      0
# 4          NA                     0                      0
# 5        2250                     0                  13075
# 6        2250                     0                  13075
# 7        3600                     0                  16000
# 8        3600                     0                  16000
# 9        3600                     0                  29075
# 10        3600                     0                  29075
# 11        3600                     0                  27950
# 12        3600                     0                  27950

# Case-by-case list for checking (4550 or 4570 combined)
case_penalties(groups[["Substantive, Rule 4550 or 4570"]]) %>%
  select(issued, case_id, fid, source_name, inspected_facility, rule_reg, penalty,
         case_novs, penalty_covers_other_novs, violation) %>%
  arrange(desc(penalty)) %>%
  write_csv("processed_data/penalties_substantive_4550_4570.csv", na = "")

# Case-by-case list for herd-size NOVs
case_penalties(groups[["Herd size"]]) %>%
  select(issued, case_id, case_fids, source_name, inspected_facility, rule_reg, penalty,
         case_novs, penalty_covers_other_novs, violation) %>%
  arrange(desc(penalty)) %>%
  write_csv("processed_data/penalties_herd_size.csv", na = "")

# dupes for case number, confirming they are for different facilities
nov %>%
  filter(substantive, rule_4550 | rule_4570) %>%
  group_by(case_number) %>%
  filter(n_distinct(fid) > 1) %>%
  select(case_number, nov_number, fid, source_name, penalty_paid, violation)
 
# # A tibble: 4 × 6
# # Groups:   case_number [2]
# case_number nov_number fid    source_name                      penalty_paid violation                                                  
# <chr>       <chr>      <chr>  <chr>                            <chr>        <chr>                                                      
# 1 S16-0484    5016062    S-3518 CALFTECH CORP.                   2250         FAILURE TO MAINTAIN LAGOON PH BETWEEN 6.5 AND 7.5 (SOUTH P…
# 2 S16-0484    5016063    S-7596 CALFTECH CORP. RANCH #1          22# ==== Violation-level analysis: substantive vs not ====================================


# Violation level analysis
# Counts NOVs, not facilities. "Not substantive" covers permitting, records/paperwork
# and the one Unclear NOV. Herd-size NOVs are shown separately where relevant.

# Rule groups for a citation-based breakdown (an NOV can cite several groups;
# it goes to the first one that matches, in this order)
rule_groups <- list(
  "Open burning"                  = rules_burn,
  "Fugitive dust"                 = rules_dust,
  "Dairy rules (4550/4570)"       = c("4550", "4570"),
  "Engines"                       = c("4702", "2250"),
  "Gasoline"                      = c("4621", "4622", "4623", "94016"),
  "Boilers and water heaters"     = c("4305", "4306", "4307", "4308", "4320"),
  "Visible emissions / nuisance"  = c("4101", "4102"),
  "Permit rules only (2010/2070/2201)" = c("2010", "2070", "2201")
)

nov_v <- nov %>%
  mutate(
    rules      = str_split(rule_reg, ",\\s*") %>% map(str_trim),
    rule_group = map_chr(rules, function(r) {
      hit <- names(rule_groups)[map_lgl(rule_groups, ~ any(r %in% .x))]
      if (length(hit)) hit[1] else "Other / none listed"
    }),
    status = if_else(substantive, "Substantive", "Not substantive"),
    year   = year(issued)
  ) %>%
  select(-rules)

violation_tables <- function(d, label) {
  cat("\n\n=====", label, "— NOVs issued", format(window_start), "to", format(data_end), "=====\n")
  
  # 1. Overall split, and by type of problem
  cat("\n-- Substantive vs not --\n")
  d %>% count(status) %>% mutate(pct = round(100 * n / sum(n), 1)) %>% print()
  d %>% count(nature) %>% mutate(pct = round(100 * n / sum(n), 1)) %>%
    arrange(desc(n)) %>% print()
  
  # 2. By rule group cited
  cat("\n-- By rule group cited --\n")
  d %>%
    count(rule_group, status) %>%
    pivot_wider(names_from = status, values_from = n, values_fill = 0) %>%
    mutate(total = Substantive + `Not substantive`,
           pct_substantive = round(100 * Substantive / total, 1)) %>%
    arrange(desc(total)) %>%
    print(n = Inf, width = Inf)
  
  # 3. NOVs citing Rule 4550 / 4570
  cat("\n-- NOVs citing Rule 4550 or 4570 --\n")
  d %>%
    filter(rule_4550 | rule_4570) %>%
    mutate(rule = case_when(rule_4550 & rule_4570 ~ "Both",
                            rule_4550             ~ "4550",
                            TRUE                  ~ "4570")) %>%
    count(rule, status) %>%
    pivot_wider(names_from = status, values_from = n, values_fill = 0) %>%
    print()
  
  # 4. Herd-size NOVs (a separate flag; they are "Not substantive" in `status`)
  cat("\n-- Herd-size NOVs --\n")
  d %>%
    summarise(novs                    = n(),
              substantive             = sum(substantive),
              herd_size               = sum(herd_size),
              substantive_or_herd     = sum(substantive_or_herd),
              pct_substantive         = round(100 * substantive / novs, 1),
              pct_substantive_or_herd = round(100 * substantive_or_herd / novs, 1)) %>%
    print(width = Inf)
  
  # 5. By year
  cat("\n-- By year --\n")
  d %>%
    count(year, status) %>%
    pivot_wider(names_from = status, values_from = n, values_fill = 0) %>%
    mutate(pct_substantive = round(100 * Substantive / (Substantive + `Not substantive`), 1)) %>%
    print(n = Inf)
  
  # 6. How the violation was found
  cat("\n-- Verification method --\n")
  d %>%
    count(verification_method, status) %>%
    pivot_wider(names_from = status, values_from = n, values_fill = 0) %>%
    arrange(desc(Substantive + `Not substantive`)) %>%
    print(n = Inf, width = Inf)
  
  # 7. Penalties: one row per settled case. A case counts as substantive if ANY of
  #    its NOVs is substantive (a mixed case's penalty can't be split).
  cat("\n-- Penalties by case --\n")
  d %>%
    mutate(penalty = parse_number(penalty_paid),
           case_id = coalesce(case_number, nov_number)) %>%
    group_by(case_id) %>%
    summarise(penalty     = first(penalty),
              substantive = any(substantive),
              mixed       = any(substantive) & !all(substantive),
              .groups = "drop") %>%
    mutate(status = if_else(substantive, "Substantive", "Not substantive")) %>%
    group_by(status) %>%
    summarise(cases           = n(),
              mixed_cases     = sum(mixed),
              missing_penalty = sum(is.na(penalty)),
              total_penalties = sum(penalty, na.rm = TRUE),
              median_penalty  = median(penalty, na.rm = TRUE),
              .groups = "drop") %>%
    print(width = Inf)
}

violation_tables(filter(nov_v, inspected_facility), "Inspected facilities")
# ==== Inspected facilities — NOVs issued 2011-01-01 to 2026-10-28 =====
#   
#   -- Substantive vs not --
#   # A tibble: 2 × 3
#   status              n   pct
# <chr>           <int> <dbl>
# 1 Not substantive   406  71.7
# 2 Substantive       160  28.3
# # A tibble: 4 × 3
# nature                                                  n   pct
# <chr>                                               <int> <dbl>
# 1 Unpermitted equipment, changes or late applications   289  51.1
# 2 Emissions or control failure                          160  28.3
# 3 Records, plans, reporting or monitoring               116  20.5
# 4 Unclear                                                 1   0.2
# 
# -- By rule group cited --
#   # A tibble: 9 × 5
#   rule_group                         `Not substantive` Substantive total pct_substantive
# <chr>                                          <int>       <int> <int>           <dbl>
#   1 Permit rules only (2010/2070/2201)               251          15   266             5.6
# 2 Engines                                           51          37    88            42  
# 3 Dairy rules (4550/4570)                           66          21    87            24.1
# 4 Open burning                                       0          44    44           100  
# 5 Gasoline                                          18          20    38            52.6
# 6 Boilers and water heaters                         10          16    26            61.5
# 7 Other / none listed                                9           0     9             0  
# 8 Visible emissions / nuisance                       1           6     7            85.7
# 9 Fugitive dust                                      0           1     1           100  
# 
# -- NOVs citing Rule 4550 or 4570 --
#   # A tibble: 2 × 3
#   rule  `Not substantive` Substantive
# <chr>             <int>       <int>
# 1 4550                  4           0
# 2 4570                 62          21
# 
# -- Herd-size NOVs --
#   # A tibble: 1 × 6
#   novs substantive herd_size substantive_or_herd pct_substantive pct_substantive_or_herd
# <int>       <int>     <int>               <int>           <dbl>                   <dbl>
#   1   566         160        29                 189            28.3                    33.4
# 
# -- By year --
#   # A tibble: 16 × 4
#   year `Not substantive` Substantive pct_substantive
# <dbl>             <int>       <int>           <dbl>
#   1  2011                48          18            27.3
# 2  2012                31           4            11.4
# 3  2013                61          15            19.7
# 4  2014                46          18            28.1
# 5  2015                21          11            34.4
# 6  2016                17           9            34.6
# 7  2017                15          10            40  
# 8  2018                19           8            29.6
# 9  2019                18           7            28  
# 10  2020                32           3             8.6
# 11  2021                23           6            20.7
# 12  2022                19           9            32.1
# 13  2023                16           5            23.8
# 14  2024                16          12            42.9
# 15  2025                18          11            37.9
# 16  2026                 6          14            70  
# 
# -- Verification method --
#   # A tibble: 23 × 3
#   verification_method                            Substantive `Not substantive`
# <chr>                                                <int>             <int>
# 1 PERMIT APPLICATION                                      10               174
# 2 RECORDS REVIEW                                          26                91
# 3 INSPECTION                                              42                33
# 4 OTHER                                                   16                31
# 5 FIRE EXTINGUISHED                                       37                 0
# 6 NA                                                      12                19
# 7 SOURCE TEST                                              2                14
# 8 NOT IN COMPLIANCE - TRANSFER TO LEGAL                    2                 9
# 9 OTHER, RECORDS REVIEW                                    2                 6
# 10 PERMIT APPLICATION, RECORDS REVIEW                       1                 6
# 11 INSPECTION, RECORDS REVIEW                               3                 2
# 12 NOT IN COMPLIANCE - NOV ISSUED                           0                 5
# 13 INSPECTION, OTHER                                        1                 3
# 14 PORTABLE ANALYZER                                        2                 2
# 15 INSPECTION, PERMIT APPLICATION                           1                 2
# 16 RECORDS REVIEW, SOURCE TEST                              1                 2
# 17 INSPECTION, PERMIT APPLICATION, RECORDS REVIEW           0                 2
# 18 OTHER, PERMIT APPLICATION                                0                 2
# 19 FIRE EXTINGUISHED, INSPECTION                            1                 0
# 20 OTHER, PERMIT APPLICATION, RECORDS REVIEW                0                 1
# 21 PEER APPLICATION                                         0                 1
# 22 PEER APPLICATION, PERMIT APPLICATION                     0                 1
# 23 VISUAL EMISSIONS EVALUATION                              1                 0
# 
# -- Penalties by case --
#   # A tibble: 2 × 6
#   status          cases mixed_cases missing_penalty total_penalties median_penalty
# <chr>           <int>       <int>           <int>           <dbl>          <dbl>
# 1 Not substantive   367           0              42         338532.            720
# 2 Substantive       149           0              18         484033.            900

violation_tables(nov_v,                             "All facilities")
# 
# ===== All facilities — NOVs issued 2011-01-01 to 2026-10-28 =====
#   
#   -- Substantive vs not --
#   # A tibble: 2 × 3
#   status              n   pct
# <chr>           <int> <dbl>
# 1 Not substantive   413    72
# 2 Substantive       161    28
# # A tibble: 4 × 3
# nature                                                  n   pct
# <chr>                                               <int> <dbl>
#   1 Unpermitted equipment, changes or late applications   292  50.9
# 2 Emissions or control failure                          161  28  
# 3 Records, plans, reporting or monitoring               120  20.9
# 4 Unclear                                                 1   0.2
# 
# -- By rule group cited --
#   # A tibble: 9 × 5
#   rule_group                         `Not substantive` Substantive total pct_substantive
# <chr>                                          <int>       <int> <int>           <dbl>
# 1 Permit rules only (2010/2070/2201)               253          15   268             5.6
# 2 Dairy rules (4550/4570)                           68          21    89            23.6
# 3 Engines                                           51          37    88            42  
# 4 Open burning                                       0          45    45           100  
# 5 Gasoline                                          21          20    41            48.8
# 6 Boilers and water heaters                         10          16    26            61.5
# 7 Other / none listed                                9           0     9             0  
# 8 Visible emissions / nuisance                       1           6     7            85.7
# 9 Fugitive dust                                      0           1     1           100  
# 
# -- NOVs citing Rule 4550 or 4570 --
#   # A tibble: 2 × 3
#   rule  `Not substantive` Substantive
# <chr>             <int>       <int>
# 1 4550                  5           0
# 2 4570                 63          21
# 
# -- Herd-size NOVs --
#   # A tibble: 1 × 6
#   novs substantive herd_size substantive_or_herd pct_substantive pct_substantive_or_herd
# <int>       <int>     <int>               <int>           <dbl>                   <dbl>
#   1   574         161        29                 190              28                    33.1
# 
# -- By year --
#   # A tibble: 16 × 4
#   year `Not substantive` Substantive pct_substantive
# <dbl>             <int>       <int>           <dbl>
#   1  2011                48          18            27.3
# 2  2012                31           4            11.4
# 3  2013                62          15            19.5
# 4  2014                46          18            28.1
# 5  2015                21          11            34.4
# 6  2016                17          10            37  
# 7  2017                16          10            38.5
# 8  2018                19           8            29.6
# 9  2019                18           7            28  
# 10  2020                32           3             8.6
# 11  2021                24           6            20  
# 12  2022                20           9            31  
# 13  2023                18           5            21.7
# 14  2024                16          12            42.9
# 15  2025                19          11            36.7
# 16  2026                 6          14            70  
# 
# -- Verification method --
#   # A tibble: 23 × 3
#   verification_method                            Substantive `Not substantive`
# <chr>                                                <int>             <int>
# 1 PERMIT APPLICATION                                      10               174
# 2 RECORDS REVIEW                                          26                92
# 3 INSPECTION                                              42                33
# 4 OTHER                                                   16                33
# 5 FIRE EXTINGUISHED                                       38                 0
# 6 NA                                                      12                20
# 7 SOURCE TEST                                              2                17
# 8 NOT IN COMPLIANCE - TRANSFER TO LEGAL                    2                 9
# 9 OTHER, RECORDS REVIEW                                    2                 6
# 10 PERMIT APPLICATION, RECORDS REVIEW                       1                 6
# 11 INSPECTION, RECORDS REVIEW                               3                 2
# 12 NOT IN COMPLIANCE - NOV ISSUED                           0                 5
# 13 INSPECTION, OTHER                                        1                 3
# 14 PORTABLE ANALYZER                                        2                 2
# 15 INSPECTION, PERMIT APPLICATION                           1                 2
# 16 RECORDS REVIEW, SOURCE TEST                              1                 2
# 17 INSPECTION, PERMIT APPLICATION, RECORDS REVIEW           0                 2
# 18 OTHER, PERMIT APPLICATION                                0                 2
# 19 FIRE EXTINGUISHED, INSPECTION                            1                 0
# 20 OTHER, PERMIT APPLICATION, RECORDS REVIEW                0                 1
# 21 PEER APPLICATION                                         0                 1
# 22 PEER APPLICATION, PERMIT APPLICATION                     0                 1
# 23 VISUAL EMISSIONS EVALUATION                              1                 0
# 
# -- Penalties by case --
#   # A tibble: 2 × 6
#   status          cases mixed_cases missing_penalty total_penalties median_penalty
# <chr>           <int>       <int>           <int>           <dbl>          <dbl>
# 1 Not substantive   373           0              43         349832.           740.
# 2 Substantive       150           0              18         486033.           900 

# NOV-level file with status and rule group, for checking
write_csv(nov_v, "processed_data/nov_violation_level.csv", na = "")




