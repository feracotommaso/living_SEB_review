# 1. Article and sources ----------------------------------------------------
# Fici et al. (2026), DOI 10.3389/fpsyg.2026.1926451.
# Original participant data are offered on author request (PDF p.12); no public
# individual dataset found in publisher/repository checks on 2026-12-01.
# Published Table 3 is the documented fallback. No author contact was sent.
paper_id <- "0154"
batch_id <- "2026-11"
matrix_id <- "0154a"
component_label <- "Main cross-sectional study"
occasion_label <- "Single cross-sectional assessment"
expected_n <- 700L
source("workflow.R")
source("R/extraction_helpers.R")
arguments <- extraction_arguments(commandArgs(trailingOnly=TRUE))
extraction_validate_scope(batch_id,paper_id,matrix_id,component_label)

# 2. Import verified originals ---------------------------------------------
sources <- extraction_originals(paper_id)
stopifnot(any(sources$path=="data/2.full_abstracting/pdfs/0154.pdf"))

# 3. Analytic sample --------------------------------------------------------
# Single full cohort: 700 university students; all mandatory questionnaire items
# complete (PDF p.5). No response-quality exclusion met both author criteria.
# Bachelor/postgraduate and covariate analyses overlap this cohort, not new samples.

# 4. Recoding and scoring ---------------------------------------------------
# No individual records are available: do not reconstruct or invent them.
# Source scoring (pp.5-6): each BESSI domain is the unweighted mean of nine items
# on 1-5; UM-S means contain Awareness=4, Importance=4, Reliance=2 items, with
# negatively worded Importance items reversed on 1-6 before averaging.
# PERMA overall is the mean of 15 items on 0-10. No item-level missingness.
# Item order/keys for the unreleased survey cannot be independently checked;
# this executable fallback transcribes observed-composite correlations directly.
# No SEB rescaling, reliability correction, partial correlation or SEM coefficient.

# 5. Canonical variable names ----------------------------------------------
matrix_variables <- c("selfmanagement","socialengagement","cooperation",
 "emotionalresilience","innovation","matteringawareness","matteringimportance",
 "matteringreliance","subjectivewellbeing")
# The last variable is overall PERMA, not life satisfaction or one PERMA domain.
# Sex/gender correlations are not published; age remains descriptive only.
codebook_resolve_variables(matrix_variables)

# 6. Scientific checks ------------------------------------------------------
# Each row below is the upper-triangular row of PDF p.7, Table 3, visually checked.
published_rows <- list(
 c(.446,.453,.423,.352,.134,.112,.212,.452),
 c(.562,.435,.436,.293,.202,.298,.371),
 c(.502,.459,.253,.251,.269,.288),
 c(.398,.237,.231,.181,.429),
 c(.119,.091,.132,.230),
 c(.500,.518,.492),
 c(.320,.449),
 c(.369))
stopifnot(identical(lengths(published_rows),8:1))

# 7. Correlations -----------------------------------------------------------
cor_matrix <- diag(1,length(matrix_variables))
dimnames(cor_matrix) <- list(matrix_variables,matrix_variables)
for(i in seq_along(published_rows)) {
 j <- seq.int(i+1L,length(matrix_variables))
 cor_matrix[i,j] <- published_rows[[i]]
 cor_matrix[j,i] <- published_rows[[i]]
}
pair_n <- matrix(expected_n,9,9,dimnames=dimnames(cor_matrix))
stopifnot(sum(!is.na(cor_matrix[upper.tri(cor_matrix)]))==36L,
 min(eigen(cor_matrix,symmetric=TRUE,only.values=TRUE)$values)>0)

# 8. Export ----------------------------------------------------------------
# Source precision (.001) preserved; originals and checksums in coding/sources.csv.
# No individual_data file is written by a published-correlation fallback.
checks <- extraction_export_published(paper_id,matrix_id,cor_matrix,pair_n,expected_n,
 "0154 main PDF p.7 Table 3; p.5 mandatory complete item responses; data access p.12",
 check_only="--check-only" %in% arguments)
cat(matrix_id,": 36 published Pearson pairs; N=700; no synthetic individuals.\n")
