# Source-backed metadata/editorial maintenance, 2026-12-03.
# Run from the repository root. Default: validate/prepare a comparison only.
# --apply imports the proposed cells through the general coding workbook and
# refreshes derived outputs via workflow.R. No correlations or reference Ns change.
source("workflow.R")
apply_changes <- "--apply" %in% commandArgs(trailingOnly = TRUE)
if (wf_book_has_edits(wf_coding_path)) stop("Import existing workbook edits first.")
before <- wf_read(wf_records_path)
after <- before
countries <- wf_read("config/coding/2026-12-03_country_recovery.csv")
dictionary <- wf_read("config/coding/country_name_dictionary.csv")

# Reproduce the 0150 country list on the already-approved analytic cohort. Only
# categorical country metadata are read; scores, sex, Ns and matrices are untouched.
original <- "data/3.meta_data/open_data/raw/0150/0 Working data file - Copycmn2.sav"
raw <- haven::read_sav(original, col_select = c(Case, Country))
old_ids <- readxl::read_excel("data/3.meta_data/open_data/d0053d.xlsx")$Case
retained <- raw[!raw$Case %in% paste0("H", as.integer(old_ids)), ]
stopifnot(nrow(retained) == 30719L)
value <- tolower(trimws(gsub("[[:space:]]+", " ", as.character(retained$Country))))
mapped <- dictionary$country[match(value, dictionary$source_value)]
identified <- sort(unique(mapped), na.last = NA)
stopifnot(identical(paste(c(identified, "Other / unresolved country entries"), collapse = "; "),
  countries$country[countries$paper_id == "0150"]))

for (i in seq_len(nrow(countries))) after$country[after$paper_id == countries$paper_id[i]] <- countries$country[i]

# Editorial changes only: remove obsolete acquisition headings, maintenance
# questions and approval-history prefixes. Scientific limitations remain explicit;
# every original note is retained in the versioned before/after comparison.
notes <- after$notes
notes <- gsub("OSF NOT WORKING\\. ?", "", notes)
notes <- gsub("User[- ]approved [0-9-]+[^:]*: ?", "", notes, ignore.case = TRUE)
notes <- gsub("User (decision|decisions|approval|clarification) ?[0-9-]+[^:]*: ?", "", notes, ignore.case = TRUE)
notes <- gsub("Historical (verification|audit) [0-9-]+: ?", "", notes, ignore.case = TRUE)
notes <- gsub("Revised [0-9-]+: ?", "", notes)
notes <- trimws(gsub("^[|[:space:]]+", "", notes))
notes <- gsub(" +\\| +", " ", notes)
replace_note <- function(id, value) notes[match(id, after$matrix_id)] <<- value
replace_note("0012a", "Only one SEB skill was assessed, without an eligible external outcome measure. Review only.")
replace_note("0023a", "Only skill-outcome correlations are available; within-skill and within-outcome correlations are not reported.")
replace_note("0023b", "Only skill-outcome correlations are available; within-skill and within-outcome correlations are not reported.")
replace_note("0027", "Short forms reuse previously reported cohorts. The article remains review-only (no new independent data); alternative short forms are not entered as independent samples. Country coverage is incomplete: the paper identifies seven countries and also reports other countries and missing geographical information.")
replace_note("0061a", "The study compares desired change and beliefs about change in skills versus personality traits. These are change-goal judgments, not SEB skill-capacity scores; the article remains review-only.")
replace_note("0129", "Living meta-analysis; review only, without a new independent participant sample for quantitative extraction.")
notes <- sub("Only one facet per domain \\(not real domain\\)\\.",
  "Each SEB domain is represented by one facet rather than a full domain score.", notes)
notes <- sub("These were excluded from the corTab Grade level\\tEthnicity Black/African-American\\tEthnicity Hispanic/Latino\\tEthnicity Asian/Asian-American\\.",
  "Grade level and ethnicity indicators are not included in the correlation matrix.", notes)
notes <- sub("Some variables excluded \\(ethnicity…\\)\\.", "Ethnicity indicators are not included in the correlation matrix.", notes)
notes <- sub("esm study ", "Between-person associations from an experience-sampling study. ", notes, fixed = TRUE)
notes <- sub("Country is mixed based on the original reported country entries\\.",
  "Countries/territories are recovered from interpretable original free-text entries in the retained analytic cohort. Blank and unresolved entries prevent a complete geographical distribution.", notes)
notes <- sub("Original acquisition date unknown", "Original acquisition date unknown", notes, fixed = TRUE)
country_notes <- c(
  `0042` = "Country identification uses the first author's presentation of this same N=4106 cohort: Italy, United States and Germany. The main article does not explicitly name the countries; no country was inferred from author affiliations.",
  `0080a` = "Participant countries are Israel, Italy and Spain (main article p.4).",
  `0138a` = "Country refers to residence: Switzerland, Germany and Austria, plus 1% in other unspecified countries. Italian nationality is reported separately and is not evidence of residence in Italy.")
for (id in names(country_notes)) {
  j <- match(id, after$matrix_id)
  if (is.na(notes[j]) || !grepl(country_notes[[id]], notes[j], fixed = TRUE))
    notes[j] <- paste(if (is.na(notes[j])) "" else notes[j], country_notes[[id]])
}
present <- !is.na(notes) & nzchar(notes)
notes[present] <- paste0(toupper(substring(trimws(notes[present]), 1, 1)), substring(trimws(notes[present]), 2))
after$notes <- trimws(notes)
changed <- !wf_text(before$country) == wf_text(after$country) | !wf_text(before$notes) == wf_text(after$notes)
after$change_note[changed] <- "2026-12-03: source-backed country recovery and editorial review of public coding notes; quantitative values unchanged."
stopifnot(identical(before[, setdiff(names(before), c("country", "notes", "change_note"))],
  after[, setdiff(names(after), c("country", "notes", "change_note"))]))
wf_validate_records(after, before)
changes <- wf_diff(before, after, "matrix_id", "coding")
dir.create("data/3.meta_data/maintenance", showWarnings = FALSE)
audit_path <- "data/3.meta_data/maintenance/2026-12-03_review_usability_changes.csv"
if (nrow(changes)) readr::write_csv(changes, audit_path, na = "")
cat(sum(changed), "records with metadata/editorial changes;", length(identified), "identified 0150 countries/territories.\n")
if (!apply_changes || !any(changed)) {
  message("Comparison prepared; use --apply to import via the workbook.")
} else {
  paths <- list.files("data/3.meta_data/matrices", full.names = TRUE)
  hashes <- vapply(paths, wf_hash, character(1))
  local_audit <- "archive_local/app_browser_preview"
  dir.create(local_audit, recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file.path(local_audit, "records_before.csv"))) file.copy(wf_records_path, file.path(local_audit, "records_before.csv"))
  if (!file.exists(file.path(local_audit, "coding_before.xlsx"))) file.copy(wf_coding_path, file.path(local_audit, "coding_before.xlsx"))
  # Include the article-level country interface for review-only records.
  wf_export_coding()
  old_views <- wf_coding_views(before)
  new_views <- wf_coding_views(after)
  book <- openxlsx::loadWorkbook(wf_coding_path)
  for (sheet in c("articoli", "campioni")) {
    for (field in intersect(c("country", "notes", "change_note"), names(new_views[[sheet]]))) {
      edit <- which(wf_text(new_views[[sheet]][[field]]) != wf_text(old_views[[sheet]][[field]]))
      if (sheet == "articoli" && field == "country")
        edit <- edit[!new_views[[sheet]]$final_decision[edit] %in% c("both", "meta")]
      for (j in edit) openxlsx::writeData(book, sheet, new_views[[sheet]][[field]][j],
        startRow = j + 1L, startCol = match(field, names(new_views[[sheet]])), colNames = FALSE)
    }
  }
  tables <- wf_coding_tables()
  evidence <- tables$evidence
  for (i in seq_len(nrow(countries))) {
    item <- as.list(rep(NA_character_, ncol(evidence))); names(item) <- names(evidence)
    item$paper_id <- countries$paper_id[i]; item$unit <- "paper"; item$field <- "country"
    item$status <- "source_verified"; item$source <- countries$source[i]
    item$page <- if (countries$paper_id[i] == "0027") "4" else if (countries$paper_id[i] == "0061") "2" else
      if (countries$paper_id[i] == "0080") "4" else if (countries$paper_id[i] == "0138") "7" else NA_character_
    item$evidence <- paste("Country recovery 2026-12-03:", countries$evidence[i])
    item$source_sha256 <- if (file.exists(countries$source[i])) wf_hash(countries$source[i]) else NA_character_
    evidence <- rbind(evidence, as.data.frame(item))
  }
  sources <- tables$sources
  for (i in which(!countries$source %in% sources$path & !countries$source %in% sources$source_reference)) {
    item <- as.list(rep(NA_character_, ncol(sources))); names(item) <- names(sources)
    item$paper_id <- countries$paper_id[i]; item$role <- "country_metadata_source"
    exists <- file.exists(countries$source[i])
    item$path <- if (exists) countries$source[i] else NA_character_
    item$sha256 <- if (exists) wf_hash(countries$source[i]) else NA_character_
    item$source_reference <- if (exists) before$doi[match(countries$paper_id[i], before$paper_id)] else countries$source[i]
    item$download_date_status <- "unknown"
    item$provenance_note <- "Consulted 2026-12-03 for country metadata only; original download date not inferred."
    sources <- rbind(sources, as.data.frame(item))
  }
  openxlsx::writeData(book, "fonti", sources, startRow = 2, colNames = FALSE)
  openxlsx::writeData(book, "evidenze", evidence, startRow = 2, colNames = FALSE)
  # Extend existing tables so the new source/evidence rows are included in Excel filters.
  # The workflow re-exports its fully styled derived workbook after import.
  openxlsx::saveWorkbook(book, wf_coding_path, overwrite = TRUE)
  preview <- wf_import_coding(save = FALSE)
  stopifnot(identical(lapply(preview$records, wf_text), lapply(after, wf_text)))
  importa_codifica()
  result <- anteprima_risultati()
  numeric <- result$changes[result$changes$dataset == "metadata" &
    !result$changes$field %in% c("country", "notes", "change_note"), ]
  stopifnot(nrow(numeric) == 0L)
  aggiorna_risultati(motivo = "Verified country lists and editorial coding-note maintenance, 2026-12-03; no quantitative changes.")
  stopifnot(identical(vapply(paths, wf_hash, character(1)), hashes), !wf_book_has_edits(wf_coding_path))
  message("Local metadata update completed; all matrix file hashes unchanged.")
}
