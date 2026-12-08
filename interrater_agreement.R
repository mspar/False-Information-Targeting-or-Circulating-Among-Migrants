# Inter-rater agreement of the title and abstract screening
#
# Florian, Marc and Sharleen screen the same Covidence records, each on their own
# sheet of Review_Screening.xlsx. This script measures how well their votes agree,
# using only the records that all three have voted on:
#   * Cohen's kappa for each pair of raters (Florian-Marc, Florian-Sharleen,
#     Marc-Sharleen)
#   * Fleiss' kappa for all three raters together
#   * a table per Covidence ID with the three votes and whether they agree
#
# Kappa is an agreement measure across many records: it compares how often the
# raters agree with how often they would agree by chance. It can therefore not
# be calculated for a single record; the per-ID table shows instead whether the
# three votes on that record agree.
#
# Votes are treated as three separate categories (yes / maybe / no); "maybe" is
# its own category and not counted as half an agreement (unweighted kappa).
#
# Style note: plain for-loops instead of map-type functions (purrr::map_*,
# sapply/lapply/vapply).

# ---- Packages ------------------------------------------------------------------

# Stop with a clear message if a required package is not installed
required_packages <- c("tidyverse", "readxl", "irr", "here")
missing_packages <- character(0)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) missing_packages <- c(missing_packages, pkg)
}
if (length(missing_packages) > 0) {
  stop("Please install these packages first: ", paste(missing_packages, collapse = ", "))
}

library(tidyverse)

# ---- Settings ------------------------------------------------------------------

screening_path <- here::here("Review_Screening.xlsx")
raters <- c("Florian", "Marc", "Sharleen")

# Vote codes as given in the legend of each sheet
vote_labels <- c("1" = "yes", "0" = "maybe", "2" = "no")

# ---- Step 1: read the three sheets ---------------------------------------------

# Each rater sheet has the rater's name in row 1, an empty row 2 and the column
# names in row 3 ("Nr.", "Covidence ID", "Note", "Tag", "Vote" in columns A to
# E; columns G onwards hold a legend and are not read). The records start in
# row 4. All cells are read as text.
read_rater_sheet <- function(path, sheet) {
  # range: from row 3, column A (the header row) down to the last row, up to
  # column E. (readxl ignores "skip" when a range is given, so the start row is
  # set in the range itself.)
  df <- readxl::read_xlsx(path, sheet = sheet,
                          range = readxl::cell_limits(c(3, 1), c(NA, 5)), col_types = "text")
  if (!all(c("Covidence ID", "Vote") %in% names(df))) {
    stop("Sheet '", sheet, "': columns 'Covidence ID' and 'Vote' not found in row 3. ",
         "Has the layout of the sheet changed?")
  }

  df <- tibble(
    covidence_id = str_trim(df[["Covidence ID"]]),
    vote = str_trim(df[["Vote"]])
  ) |>
    filter(!is.na(covidence_id), covidence_id != "")

  # Each record may appear only once per sheet
  duplicated_ids <- unique(df$covidence_id[duplicated(df$covidence_id)])
  if (length(duplicated_ids) > 0) {
    stop("Sheet '", sheet, "': Covidence ID(s) listed more than once: ",
         paste(duplicated_ids, collapse = ", "))
  }

  # Votes must be one of the codes in the legend; anything else is reported and
  # treated as "no vote"
  invalid <- !is.na(df$vote) & !(df$vote %in% names(vote_labels))
  if (any(invalid)) {
    warning("Sheet '", sheet, "': unknown vote code(s) treated as missing for Covidence ID(s) ",
            paste(df$covidence_id[invalid], collapse = ", "))
    df$vote[invalid] <- NA_character_
  }

  # Replace the codes with readable labels
  df$vote <- unname(vote_labels[df$vote])
  df
}

# ---- Step 2: combine into one table, one row per Covidence ID ------------------

# For each rater: read the sheet, rename the vote column after the rater
# (vote_florian, ...) and join it to the table built so far by Covidence ID
votes <- NULL
for (rater in raters) {
  rater_votes <- read_rater_sheet(screening_path, rater)
  names(rater_votes)[names(rater_votes) == "vote"] <- paste0("vote_", str_to_lower(rater))
  votes <- if (is.null(votes)) rater_votes else full_join(votes, rater_votes, by = "covidence_id")
}
vote_columns <- paste0("vote_", str_to_lower(raters))

# Number of votes per record (0 to 3)
votes$n_votes <- rowSums(!is.na(votes[, vote_columns]))

# Overview: how many votes has each rater cast, and how many records have
# 0, 1, 2 or 3 votes?
votes_per_rater <- tibble(
  rater = raters,
  n_votes = colSums(!is.na(votes[, vote_columns]))
)
print(votes_per_rater)

coverage <- votes |>
  count(n_votes, name = "n_records")
print(coverage)

# ---- Step 3: keep the records voted on by all three ----------------------------

votes_complete <- votes |> filter(n_votes == length(raters))

if (nrow(votes_complete) == 0) {
  message("No Covidence ID has a vote from all three raters yet; agreement cannot be calculated.")
} else {

  # ---- Step 4: agreement per Covidence ID --------------------------------------

  # For each record: how many different votes were cast?
  #   1 -> all agree, 2 -> two of three agree, 3 -> all differ
  n_different <- integer(nrow(votes_complete))
  for (i in seq_len(nrow(votes_complete))) {
    n_different[i] <- length(unique(unlist(votes_complete[i, vote_columns])))
  }
  agreement_by_id <- votes_complete |>
    select(covidence_id, all_of(vote_columns)) |>
    mutate(agreement = c("all agree", "2 of 3 agree", "all differ")[n_different]) |>
    arrange(agreement, covidence_id)

  agreement_summary <- agreement_by_id |>
    count(agreement) |>
    mutate(pct = round(100 * n / sum(n), 1))

  # ---- Step 5: Cohen's kappa for each pair of raters ---------------------------

  # Interpretation of kappa after Landis & Koch (1977)
  kappa_label <- function(k) {
    if (is.na(k)) return(NA_character_)
    if (k < 0) return("poor")
    if (k <= 0.20) return("slight")
    if (k <= 0.40) return("fair")
    if (k <= 0.60) return("moderate")
    if (k <= 0.80) return("substantial")
    "almost perfect"
  }

  # All pairs of raters: Florian-Marc, Florian-Sharleen, Marc-Sharleen
  rater_pairs <- combn(raters, 2)
  pair_results <- vector("list", ncol(rater_pairs))
  for (p in seq_len(ncol(rater_pairs))) {
    pair <- rater_pairs[, p]
    pair_votes <- as.data.frame(votes_complete[, paste0("vote_", str_to_lower(pair))])

    # irr::kappa2(): Cohen's kappa for two raters, unweighted
    # irr::agree(): share of records with identical votes, in percent
    k <- irr::kappa2(pair_votes, weight = "unweighted")
    pair_results[[p]] <- tibble(
      pair = paste(pair, collapse = " - "),
      n = k$subjects,
      pct_agreement = round(irr::agree(pair_votes)$value, 1),
      kappa = round(k$value, 3),
      p_value = signif(k$p.value, 3),
      interpretation = kappa_label(k$value)
    )
  }
  kappa_pairs <- bind_rows(pair_results)

  # ---- Step 6: Fleiss' kappa for all three raters ------------------------------

  # irr::kappam.fleiss(): the generalisation of Cohen's kappa to more than two
  # raters
  fleiss <- irr::kappam.fleiss(as.data.frame(votes_complete[, vote_columns]))
  kappa_all <- tibble(
    raters = paste(raters, collapse = ", "),
    n = fleiss$subjects,
    pct_agreement = round(irr::agree(as.data.frame(votes_complete[, vote_columns]))$value, 1),
    kappa = round(fleiss$value, 3),
    p_value = signif(fleiss$p.value, 3),
    interpretation = kappa_label(fleiss$value)
  )

  # ---- Step 7: results -----------------------------------------------------------

  # Note: if a rater gave the same vote to every record, or two raters agree on
  # everything with only one category used, kappa is not defined and shows NaN.
  message(sprintf("Agreement calculated on %d Covidence IDs with votes from all three raters",
                   nrow(votes_complete)))
  print(kappa_pairs)
  print(kappa_all)
  print(agreement_summary)
  print(agreement_by_id, n = Inf)

  agreement_path <- here::here("interrater_agreement_by_id.csv")
  write_csv(agreement_by_id, agreement_path, na = "")
  message("Written: ", agreement_path)
}
