# =============================================================================
# population_ageing_adl_extension.R
#
# Follow-up to population_ageing_eda.R: out-of-pocket medical spending and
# difficulty with activities of daily living (ADLs), within each age group.
# RAND HRS Longitudinal File 1992-2022 (V2), Wave 16 (2022 interviews)
#
# Research question
#   Within each age group (65-74, 75-84, 85+), how do
#     (a) the percentage with any out-of-pocket medical spending, and
#     (b) the median amount among those who spent more than $0
#   differ between respondents with and without difficulty in at least one
#   daily activity?
#
# This script does NOT change population_ageing_eda.R, hrs_scoped.csv or any
# file in outputs/. It only READS outputs/summary_by_age_group.csv (to check
# that it reproduces the original numbers) and writes everything new to
# outputs/adl_extension/.
#
# How to run: open a terminal in the "Data Analytics" folder and type
#   Rscript population_ageing_adl_extension.R
# (Run population_ageing_eda.R first; this script needs its summary CSV.)
#
# Page references used in the comments
#   L2 p. N       = notes/lecture02-eda.pdf, PDF page N
#   L3 p. N       = notes/lecture03-eda-visualize.pdf, PDF page N
#   codebook p. N = randhrs1992_2022v2_STATA/randhrs1992_2022v2.pdf, page N
# =============================================================================

library(dplyr)
library(ggplot2)

# The script uses relative paths, so it must be run from the project folder.
if (!file.exists("hrs_scoped.csv")) {
  stop("Cannot find hrs_scoped.csv. Run this script from the 'Data Analytics' ",
       "folder. The current working directory is: ", getwd())
}
if (!file.exists("outputs/summary_by_age_group.csv")) {
  stop("Cannot find outputs/summary_by_age_group.csv. Run ",
       "population_ageing_eda.R first.")
}

# Take a "fingerprint" of every file this script must not change: the source
# data, the original script and the original outputs. tools::md5sum() gives
# each file a code that changes if the file changes. We compare the codes
# again at the end (section 4).
original_outputs <- list.files("outputs", full.names = TRUE)
original_outputs <- original_outputs[!dir.exists(original_outputs)]
protected_files <- c("hrs_scoped.csv", "population_ageing_eda.R",
                     original_outputs)
fingerprints_before <- tools::md5sum(protected_files)

# Every new file goes into outputs/adl_extension/.
out_dir <- "outputs/adl_extension"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)


# =============================================================================
# 1. ACQUIRE AND CLEAN
# =============================================================================

# ---- 1a. Read and check the data (same checks as the original script) ------
# read.csv() as in L3 p. 1.
hrs <- read.csv("hrs_scoped.csv")
cat("Rows read from hrs_scoped.csv:", nrow(hrs), "\n")

# The six columns this extension needs:
#   hhidpn, r16iwstat, r16agey_b, r16oopmd, r16wtresp  as in the original script
#   r16adl5a  number of the five ADLs (bathing, eating, dressing, walking
#             across a room, getting in or out of bed) where the respondent
#             reports any difficulty, 0-5 (codebook p. 17 and p. 1251;
#             label "Any Diff-sum of ADLs /0-5", p. 1247)
needed_columns <- c("hhidpn", "r16iwstat", "r16agey_b", "r16oopmd",
                    "r16wtresp", "r16adl5a")

missing_columns <- setdiff(needed_columns, names(hrs))
if (length(missing_columns) > 0) {
  stop("hrs_scoped.csv does not contain these required columns: ",
       paste(missing_columns, collapse = ", "))
}

# All six columns must be numbers. (We print only the column types.)
column_types <- sapply(hrs[needed_columns], class)
print(column_types)
for (column in needed_columns) {
  if (!is.numeric(hrs[[column]])) {
    stop("Column ", column, " should be numeric but was read as ",
         class(hrs[[column]])[1], ".")
  }
}

# Respondent IDs must be present and unique.
n_missing_ids <- sum(is.na(hrs$hhidpn))
n_duplicate_ids <- sum(duplicated(hrs$hhidpn))
if (n_missing_ids > 0) {
  stop(n_missing_ids, " rows have a missing respondent ID (hhidpn).")
}
if (n_duplicate_ids > 0) {
  stop(n_duplicate_ids, " rows repeat a respondent ID (hhidpn).")
}
cat("ID check passed: every row has its own hhidpn.\n")

# A quick look at the values of the other five columns (aggregates only;
# hhidpn is not summarised because its minimum and maximum would be IDs).
print(table(hrs$r16iwstat))
print(summary(hrs[c("r16iwstat", "r16agey_b", "r16oopmd", "r16wtresp",
                    "r16adl5a")]))

# Compare r16adl5a with the codebook's printed Wave 16 summary
# (codebook p. 1249: N = 15718, minimum 0, maximum 5). Re-checked in 3c.
adl_n <- sum(!is.na(hrs$r16adl5a))
adl_min <- min(hrs$r16adl5a, na.rm = TRUE)
adl_max <- max(hrs$r16adl5a, na.rm = TRUE)
cat("r16adl5a in the CSV: N =", adl_n, "| min =", adl_min, "| max =", adl_max,
    "\n")

# Keep only the six columns (income and self-rated health are not used).
hrs <- hrs[, needed_columns]

# ---- 1b. The same eligible sample as the original analysis ------------------
# Interviewed in Wave 16, aged 65+, finite positive weight, and finite
# spending of $0 or more (genuine zeros are kept). As in the original, the
# weight is ONLY a yes/no rule for who is in the sample; it is never used in a
# calculation, so every respondent counts as one person.
eligible <- hrs %>%
  filter(r16iwstat == 1) %>%
  filter(!is.na(r16agey_b) & r16agey_b >= 65) %>%
  filter(is.finite(r16wtresp) & r16wtresp > 0) %>%
  filter(is.finite(r16oopmd) & r16oopmd >= 0)

# The same age groups as the original script (an ordered factor).
eligible <- eligible %>%
  mutate(age_group = case_when(
    r16agey_b < 75 ~ "65-74",
    r16agey_b < 85 ~ "75-84",
    r16agey_b >= 85 ~ "85+"
  )) %>%
  mutate(age_group = factor(age_group,
                            levels = c("65-74", "75-84", "85+"),
                            ordered = TRUE))
cat("Eligible respondents with valid spending:", nrow(eligible), "\n")

# Every age group must have people in it, or the tables below cannot line up.
if (any(table(eligible$age_group) == 0)) {
  stop("At least one age group has no eligible respondents. ",
       "The extension needs all three age groups.")
}

# ---- 1c. Check that we reproduce the original results -----------------------
# Before excluding anyone for ADL data, recompute the original age-group
# summary and compare it with the saved file outputs/summary_by_age_group.csv.
recomputed <- eligible %>%
  group_by(age_group) %>%
  summarise(
    analysis_n = n(),
    spender_n = sum(r16oopmd > 0),
    pct_any = 100 * spender_n / analysis_n,
    median_spender = ifelse(spender_n > 0, median(r16oopmd[r16oopmd > 0]), NA)
  )
original <- read.csv("outputs/summary_by_age_group.csv")

if (!identical(original$age_group, as.character(recomputed$age_group))) {
  stop("The age groups differ from outputs/summary_by_age_group.csv.")
}
# same_number() is TRUE when two numbers are equal apart from tiny rounding in
# the saved file (abs(a - b) < 1e-9), or when both are NA (for example a
# median for a group with no spenders).
same_number <- function(a, b) {
  (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < 1e-9)
}
original_check <- data.frame(
  age_group = original$age_group,
  original_analysis_n = original$analysis_n,
  recomputed_analysis_n = recomputed$analysis_n,
  original_spender_n = original$spender_n,
  recomputed_spender_n = recomputed$spender_n,
  original_pct_any = original$pct_any,
  recomputed_pct_any = recomputed$pct_any,
  original_median_spender = original$median_spender,
  recomputed_median_spender = recomputed$median_spender
)
original_check$matches <-
  original_check$original_analysis_n == original_check$recomputed_analysis_n &
  original_check$original_spender_n == original_check$recomputed_spender_n &
  same_number(original_check$original_pct_any,
              original_check$recomputed_pct_any) &
  same_number(original_check$original_median_spender,
              original_check$recomputed_median_spender)
print(original_check)
write.csv(original_check, file.path(out_dir, "check_original_summary.csv"),
          row.names = FALSE)
if (!isTRUE(all(original_check$matches))) {
  stop("The recomputed numbers do not match outputs/summary_by_age_group.csv. ",
       "Check the sample rules before going further.")
}
cat("Original age-group counts and spending summaries reproduced exactly.\n")

# ---- 1d. Classify the ADL count ---------------------------------------------
# How RAND builds it: a task counts as a difficulty if the answer was "yes" or
# "can't do", or if the answer was "don't do", "don't know" or "refuse" but
# the respondent reported getting help with it; tasks skipped because no
# earlier difficulty was reported are coded as no difficulty (codebook
# p. 1093). Other missing answers (including "don't do" without help) add 0
# to the count, which is missing only when all five answers are missing
# (codebook p. 1251). That is why 0 is called "No difficulty recorded".
#   missing  = NA. Kept as missing, never turned into 0 (in line with
#              L2 pp. 9-10, which keeps missing values as NA)
#   invalid  = not a whole number from 0 to 5
#   "No difficulty recorded"  = 0
#   "At least one difficulty" = 1, 2, 3, 4 or 5
eligible <- eligible %>%
  mutate(adl_status = case_when(
    is.na(r16adl5a) ~ "missing",
    r16adl5a < 0 | r16adl5a > 5 | r16adl5a != round(r16adl5a) ~ "invalid",
    r16adl5a == 0 ~ "No difficulty recorded",
    r16adl5a >= 1 ~ "At least one difficulty"
  ))

# ---- 1e. ADL data quality and how common ADL difficulty is, by age group ----
# Missing and invalid ADL values are reported here and left out of the
# extension only (the original results above keep everyone).
# pct_at_least_one uses everyone with valid ADL data as the denominator.
adl_quality <- eligible %>%
  group_by(age_group) %>%
  summarise(
    eligible_n = n(),
    adl_missing = sum(adl_status == "missing"),
    adl_invalid = sum(adl_status == "invalid"),
    adl_valid_n = sum(adl_status == "No difficulty recorded" |
                        adl_status == "At least one difficulty"),
    no_difficulty_n = sum(adl_status == "No difficulty recorded"),
    at_least_one_n = sum(adl_status == "At least one difficulty"),
    pct_at_least_one = ifelse(adl_valid_n > 0,
                              100 * at_least_one_n / adl_valid_n, NA),
    spender_n = sum(r16oopmd > 0),
    spenders_adl_missing_or_invalid = sum((adl_status == "missing" |
                                             adl_status == "invalid") &
                                            r16oopmd > 0)
  )
print(adl_quality)
write.csv(adl_quality, file.path(out_dir, "adl_data_quality_by_age_group.csv"),
          row.names = FALSE)


# =============================================================================
# 2. EXPLORE
# =============================================================================

# ---- 2a. The six age-by-ADL subgroups -----------------------------------------
# Keep only respondents with valid ADL data. adl_group is a factor so that
# "No difficulty recorded" always comes first.
adl_sample <- eligible %>%
  filter(adl_status == "No difficulty recorded" |
           adl_status == "At least one difficulty") %>%
  mutate(adl_group = factor(adl_status,
                            levels = c("No difficulty recorded",
                                       "At least one difficulty")))

# One row per age group and ADL group: comparing groups defined by two
# categorical variables (L2 pp. 15-16 count combinations of two categories).
# .drop = FALSE keeps a row even if a subgroup were empty; then pct_any is NA.
# .groups = "drop" returns an ordinary (ungrouped) table.
adl_summary <- adl_sample %>%
  group_by(age_group, adl_group, .drop = FALSE) %>%
  summarise(
    analysis_n = n(),
    spender_n = sum(r16oopmd > 0),
    pct_any = ifelse(analysis_n > 0, 100 * spender_n / analysis_n, NA),
    median_spender = ifelse(spender_n > 0, median(r16oopmd[r16oopmd > 0]), NA),
    .groups = "drop"
  )
print(adl_summary)
write.csv(adl_summary, file.path(out_dir, "adl_subgroup_summary.csv"),
          row.names = FALSE)

# ---- 2b. Differences within each age group ------------------------------------
# "At least one difficulty" minus "No difficulty recorded": percentage points
# (pp) for pct_any and US dollars for median_spender. x[condition] picks the
# value of x in the row where the condition is TRUE.
adl_differences <- adl_summary %>%
  group_by(age_group) %>%
  summarise(
    pct_any_no_difficulty = pct_any[adl_group == "No difficulty recorded"],
    pct_any_with_difficulty = pct_any[adl_group == "At least one difficulty"],
    pct_any_diff_pp = pct_any_with_difficulty - pct_any_no_difficulty,
    median_no_difficulty = median_spender[adl_group == "No difficulty recorded"],
    median_with_difficulty =
      median_spender[adl_group == "At least one difficulty"],
    median_diff_usd = median_with_difficulty - median_no_difficulty
  )

# Within each age group: which ADL group was more likely to pay anything, and
# which group's spenders had the higher median? (No direction is assumed.)
adl_differences <- adl_differences %>%
  mutate(
    more_likely_to_pay = case_when(
      pct_any_diff_pp > 0 ~ "At least one difficulty",
      pct_any_diff_pp < 0 ~ "No difficulty recorded",
      pct_any_diff_pp == 0 ~ "Same"
    ),
    higher_median_among_spenders = case_when(
      median_diff_usd > 0 ~ "At least one difficulty",
      median_diff_usd < 0 ~ "No difficulty recorded",
      median_diff_usd == 0 ~ "Same"
    ),
    # NA if either comparison is a tie (then no group is "higher").
    same_group_on_both = ifelse(more_likely_to_pay == "Same" |
                                  higher_median_among_spenders == "Same",
                                NA,
                                more_likely_to_pay == higher_median_among_spenders)
  ) %>%
  mutate(
    pct_any_diff_pp = round(pct_any_diff_pp, 2),
    median_diff_usd = round(median_diff_usd, 2)
  )
print(adl_differences)
write.csv(adl_differences, file.path(out_dir, "adl_differences_by_age_group.csv"),
          row.names = FALSE)

cat("\nWithin each age group:\n")
for (i in seq_len(nrow(adl_differences))) {
  cat(" ", as.character(adl_differences$age_group[i]),
      "| more likely to pay anything:", adl_differences$more_likely_to_pay[i],
      "| higher median among spenders:",
      adl_differences$higher_median_among_spenders[i],
      "| same group on both:", adl_differences$same_group_on_both[i], "\n")
}

# ---- 2c. Grouped bar charts ---------------------------------------------------
# The two ADL groups sit side by side within each age group: fill = a second
# variable with dodged bars (L3 p. 31, "group bars together by a second
# variable"). position_dodge(width = 0.9) does what position = "dodge" does;
# width = 0.8 leaves a small gap between the two bars, and the labels use the
# same position_dodge(width = 0.9) so each sits above its own bar.
# scale_fill_manual() picks the colours (L3 p. 33): blue and orange. The
# legend and the value labels also name every bar, so colour is never the
# only cue.
# na.rm = TRUE: an empty subgroup (NA) would simply have no bar, without a
# warning (L2 pp. 9-10).
adl_colours <- c("No difficulty recorded" = "#2a78d6",
                 "At least one difficulty" = "#eb6834")
period_note <- paste0("Out-of-pocket spending since the previous interview ",
                      "(or the last 2 years for new interviewees).\n",
                      "Not a yearly amount. Nominal US dollars (not adjusted ",
                      "for inflation).")
sample_note <- paste0("Source: RAND HRS 1992-2022 (V2), Wave 16 (2022). ",
                      "Unweighted comparisons within the analysed sample\n",
                      "(interviewed, aged 65+, positive person-level weight, ",
                      "valid ADL data), not U.S. population estimates.")

# Fig A: percentage with any spending.
pct_chart <- ggplot(adl_summary,
                    aes(x = age_group, y = pct_any, fill = adl_group)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9),
           width = 0.8, na.rm = TRUE) +
  geom_text(aes(label = sprintf("%.1f%%", pct_any)),
            position = position_dodge(width = 0.9), vjust = -0.3,
            na.rm = TRUE) +
  scale_fill_manual(values = adl_colours) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(title = "Fig A. Share with any out-of-pocket medical spending, by ADL difficulty",
       subtitle = paste0("Any spending = more than $0 since the previous ",
                         "interview\n(or in the last 2 years for new ",
                         "interviewees). Not a yearly measure."),
       x = "Age group",
       y = "Respondents with any spending (%)",
       fill = "Daily activities (ADLs):",
       caption = sample_note) +
  theme(legend.position = "top")
ggsave(file.path(out_dir, "fig_adl_pct_any_spending.png"), pct_chart,
       width = 8, height = 5.5, dpi = 150)

# Fig B: median amount among spenders.
# Leave 15% space above the tallest bar so the value labels fit. (The extra 1
# inside max() only matters if every median were NA.)
median_top <- 1.15 * max(adl_summary$median_spender, 1, na.rm = TRUE)
# sprintf("$%s", x) puts a $ in front of each formatted amount.
median_chart <- ggplot(adl_summary,
                       aes(x = age_group, y = median_spender, fill = adl_group)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9),
           width = 0.8, na.rm = TRUE) +
  geom_text(aes(label = sprintf("$%s", format(round(median_spender),
                                              big.mark = ",", trim = TRUE))),
            position = position_dodge(width = 0.9), vjust = -0.3,
            na.rm = TRUE) +
  scale_fill_manual(values = adl_colours) +
  coord_cartesian(ylim = c(0, median_top)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Fig B. Median out-of-pocket medical spending among spenders, by ADL difficulty",
       subtitle = period_note,
       x = "Age group",
       y = "Median spending among spenders (US dollars)",
       fill = "Daily activities (ADLs):",
       caption = sample_note) +
  theme(legend.position = "top")
ggsave(file.path(out_dir, "fig_adl_median_spending.png"), median_chart,
       width = 8, height = 5.5, dpi = 150)


# =============================================================================
# 3. CHECKS
# =============================================================================
# Read the saved tables back and check them. Each check is TRUE or FALSE.
#   identical(a, b)  TRUE only for an exact match (used for text)
#   all.equal(a, b)  TRUE if numbers match apart from tiny rounding;
#                    isTRUE() turns any other answer into FALSE
summary_csv <- read.csv(file.path(out_dir, "adl_subgroup_summary.csv"))
quality_csv <- read.csv(file.path(out_dir, "adl_data_quality_by_age_group.csv"))
differences_csv <- read.csv(file.path(out_dir, "adl_differences_by_age_group.csv"))

# ---- 3a. Do the subgroups add back up to the original counts? ---------------
# For each age group: both ADL subgroups + missing + invalid ADL must equal the
# original analysis_n, and the same for spenders.
subgroup_totals <- summary_csv %>%
  group_by(age_group) %>%
  summarise(subgroup_analysis_n = sum(analysis_n),
            subgroup_spender_n = sum(spender_n))
reconciliation <- data.frame(
  age_group = original$age_group,
  original_analysis_n = original$analysis_n,
  subgroups_plus_missing_invalid =
    subgroup_totals$subgroup_analysis_n + quality_csv$adl_missing +
    quality_csv$adl_invalid,
  original_spender_n = original$spender_n,
  subgroup_spenders_plus_missing_invalid =
    subgroup_totals$subgroup_spender_n +
    quality_csv$spenders_adl_missing_or_invalid
)
print(reconciliation)

# ---- 3b. Recompute the differences from the saved summary -------------------
no_rows <- summary_csv$adl_group == "No difficulty recorded"
with_rows <- summary_csv$adl_group == "At least one difficulty"
expected_pp <- as.numeric(round(summary_csv$pct_any[with_rows] -
                                  summary_csv$pct_any[no_rows], 2))
expected_usd <- as.numeric(round(summary_csv$median_spender[with_rows] -
                                   summary_csv$median_spender[no_rows], 2))

# ---- 3c. The numbers the charts actually drew --------------------------------
# layer_data() returns them (layer 1 = bars, layer 2 = labels). Sorting by
# "group" puts them in the same order as the rows of the summary table.
# layer_data() still lists rows whose value is NA (they are just not drawn),
# so we drop those rows and compare with the non-NA rows of the CSV.
pct_bars <- layer_data(pct_chart, 1)
pct_bars <- pct_bars[order(pct_bars$group), ]
pct_bars <- pct_bars[!is.na(pct_bars$y), ]
pct_labels <- layer_data(pct_chart, 2)
pct_labels <- pct_labels[order(pct_labels$group), ]
pct_labels <- pct_labels[!is.na(pct_labels$y), ]
median_bars <- layer_data(median_chart, 1)
median_bars <- median_bars[order(median_bars$group), ]
median_bars <- median_bars[!is.na(median_bars$y), ]
median_labels <- layer_data(median_chart, 2)
median_labels <- median_labels[order(median_labels$group), ]
median_labels <- median_labels[!is.na(median_labels$y), ]
# as.numeric(): if a column were all NA, read.csv() would read it as TRUE/FALSE.
csv_pct <- as.numeric(summary_csv$pct_any[!is.na(summary_csv$pct_any)])
csv_median <- as.numeric(
  summary_csv$median_spender[!is.na(summary_csv$median_spender)])

checks <- data.frame(
  check = c(
    "hhidpn has no missing or duplicate values",
    "Recomputed original age-group results match outputs/summary_by_age_group.csv",
    "r16adl5a N, minimum and maximum match the codebook (p. 1249)",
    "Every eligible respondent has exactly one ADL status",
    "ADL subgroups + missing + invalid ADL = original analysis_n (every age group)",
    "ADL subgroup spenders + spenders with missing/invalid ADL = original spender_n",
    "All six age-by-ADL subgroup rows are present",
    "spender_n <= analysis_n in every subgroup",
    "pct_any is between 0 and 100 in every subgroup (NA only if empty)",
    "pct_at_least_one is between 0 and 100 in every age group",
    "Differences = 'At least one difficulty' minus 'No difficulty recorded'",
    "Fig A bar heights equal pct_any in the subgroup summary CSV",
    "Fig A value labels equal pct_any in the subgroup summary CSV (1 decimal)",
    "Fig B bar heights equal median_spender in the subgroup summary CSV",
    "Fig B value labels equal median_spender in the summary CSV (whole dollars)"
  ),
  passed = c(
    n_missing_ids == 0 && n_duplicate_ids == 0,
    isTRUE(all(original_check$matches)),
    isTRUE(adl_n == 15718 && adl_min == 0 && adl_max == 5),
    !any(is.na(eligible$adl_status)),
    isTRUE(all(reconciliation$subgroups_plus_missing_invalid ==
                 reconciliation$original_analysis_n)),
    isTRUE(all(reconciliation$subgroup_spenders_plus_missing_invalid ==
                 reconciliation$original_spender_n)),
    nrow(summary_csv) == 6,
    isTRUE(all(summary_csv$spender_n <= summary_csv$analysis_n)),
    isTRUE(all(is.na(summary_csv$pct_any) == (summary_csv$analysis_n == 0))) &&
      isTRUE(all(csv_pct >= 0 & csv_pct <= 100)),
    isTRUE(all(is.na(quality_csv$pct_at_least_one) ==
                 (quality_csv$adl_valid_n == 0))) &&
      isTRUE(all(quality_csv$pct_at_least_one >= 0 &
                   quality_csv$pct_at_least_one <= 100, na.rm = TRUE)),
    isTRUE(all.equal(as.numeric(differences_csv$pct_any_diff_pp), expected_pp)) &&
      isTRUE(all.equal(as.numeric(differences_csv$median_diff_usd),
                       expected_usd)),
    isTRUE(all.equal(pct_bars$y, csv_pct)),
    identical(pct_labels$label, sprintf("%.1f%%", csv_pct)),
    isTRUE(all.equal(median_bars$y, csv_median)),
    identical(median_labels$label,
              sprintf("$%s", format(round(csv_median), big.mark = ",",
                                    trim = TRUE)))
  )
)


# =============================================================================
# 4. FINAL CHECK: the original files are unchanged
# =============================================================================
fingerprints_after <- tools::md5sum(protected_files)
# Also list outputs/ again: no new file may appear directly in outputs/.
current_outputs <- list.files("outputs", full.names = TRUE)
current_outputs <- current_outputs[!dir.exists(current_outputs)]
checks <- rbind(checks, data.frame(
  check = c("hrs_scoped.csv, population_ageing_eda.R and original outputs/ files are unchanged",
            "No new files were added directly to outputs/ (only to outputs/adl_extension/)"),
  passed = c(identical(fingerprints_before, fingerprints_after),
             identical(sort(current_outputs), sort(original_outputs)))
))
print(checks)
write.csv(checks, file.path(out_dir, "adl_check_results.csv"), row.names = FALSE)

if (!all(checks$passed)) {
  stop("At least one check failed. Open outputs/adl_extension/",
       "adl_check_results.csv to see which.")
}
cat("All", nrow(checks), "checks passed.\n")

# The written findings are outputs/adl_extension/findings.md. Their numbers are
# copied from the files saved above, never typed in from memory.
cat("\nDone. New results are in", out_dir, "\n")
cat("R version:", R.version.string,
    "| dplyr", as.character(packageVersion("dplyr")),
    "| ggplot2", as.character(packageVersion("ggplot2")), "\n")
