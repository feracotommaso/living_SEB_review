# 1. Article and sources ----------------------------------------------------
# Shu et al. (2026), DOI 10.3390/children13111524.
# Human adjudication on 2026-12-01 accepted BESSI source validity with explicit
# age/language/informant limitations, four teachers and possible rater halo.
# Original individuals are not public because of child privacy/ethics (PDF p.13).
paper_id <- "0156"
batch_id <- "2026-11"
matrix_id <- "0156a"
component_label <- "Main cross-sectional study"
occasion_label <- "Single cross-sectional assessment"
expected_n <- 133L
source("workflow.R")
source("R/extraction_helpers.R")
arguments <- extraction_arguments(commandArgs(trailingOnly=TRUE))
extraction_validate_scope(batch_id,paper_id,matrix_id,component_label)

# 2. Import verified originals ---------------------------------------------
sources <- extraction_originals(paper_id)
stopifnot(all(c("data/2.full_abstracting/pdfs/0156.pdf",
 "data/2.full_abstracting/pdfs/0156_supplement.pdf") %in% sources$path))

# 3. Analytic sample --------------------------------------------------------
# One full cross-sectional cohort (133), not additional independent samples for
# Dance (43), Sports (40), No activity (50) or the overlapping girls-only analysis.
# Select all full-sample zero-order correlations in Figure 3A, not adjusted models.

# 4. Recoding and scoring ---------------------------------------------------
# No individual records available; do not generate plausible-looking individuals.
# Published scoring: unmodified standard Chinese teacher-report BESSI-45 capacity
# form, nine items/domain (supplement S1); 1-5 domain scores are used unchanged.
# Exact unreleased item columns and missing-item rules cannot be verified.
# Each SEBT direction averages three valid trials, normalized as mean reach /
# leg length *100; the overall score averages the six directions (main PDF p.4).
# Supplement S2 p.2: right-posterolateral and overall mean each have n=132,
# one missing observation, despite nominal N=133 in Figure 3. S5 gives nominal
# subgroup Ns. Retain the discrepancy and use the explicit S2 missingness for
# full-sample pair Ns; never pool subgroup correlations or impute missing values.

# 5. Canonical variable names ----------------------------------------------
bessi_variables <- paste0(c("selfmanagement","socialengagement","cooperation",
 "emotionalresilience","innovation"),"other")
motor_variables <- paste0(c("posturalcontrolleftanterior","posturalcontrolleftposteromedial",
 "posturalcontrolleftposterolateral","posturalcontrolrightanterior",
 "posturalcontrolrightposteromedial","posturalcontrolrightposterolateral",
 "posturalcontrol"),"task")
matrix_variables <- c(bessi_variables,motor_variables)
codebook_resolve_variables(matrix_variables)
# Sex and age are described in coding but their correlations are not published.

# 6. Scientific checks ------------------------------------------------------
# Rows are Left anterior, Left posteromedial, Left posterolateral, Right anterior,
# Right posteromedial, Right posterolateral, six-direction mean. Columns are
# SMS, SES, CS, ERS, IS. Values below were checked against rendered Figure 3A.
published_cross <- matrix(c(
 -.01,.04,-.10,-.11,.01,
  .04,.06,.04,.01,.13,
  .04,.04,.14,.09,.19,
 -.07,-.03,-.09,-.12,.00,
  .07,.05,.15,.12,.19,
  .02,.07,.09,.04,.15,
  .03,.05,.06,.02,.14),nrow=7,byrow=TRUE,
 dimnames=list(motor_variables,bessi_variables))
motor_n <- c(133L,133L,133L,133L,133L,132L,132L)

# 7. Correlations -----------------------------------------------------------
# No BESSI-BESSI or motor-motor values are published. Keep their correlations
# and pair Ns NA. Do not treat the reported .61-.92 range as identifiable cells.
cor_matrix <- matrix(NA_real_,12,12,dimnames=list(matrix_variables,matrix_variables))
diag(cor_matrix) <- 1
cor_matrix[motor_variables,bessi_variables] <- published_cross
cor_matrix[bessi_variables,motor_variables] <- t(published_cross)
pair_n <- matrix(NA_real_,12,12,dimnames=dimnames(cor_matrix))
diag(pair_n) <- c(rep(133L,5),motor_n)
pair_n[motor_variables,bessi_variables] <- matrix(motor_n,7,5)
pair_n[bessi_variables,motor_variables] <- t(matrix(motor_n,7,5))
stopifnot(sum(!is.na(cor_matrix[upper.tri(cor_matrix)]))==35L,
 sum(is.na(cor_matrix[upper.tri(cor_matrix)]))==31L)

# 8. Export ----------------------------------------------------------------
# Source precision (.01) preserved. Matrix incompleteness is reported, not repaired.
# Original individual data remain a separate acquisition task; no contact sent.
checks <- extraction_export_published(paper_id,matrix_id,cor_matrix,pair_n,expected_n,
 "0156 main PDF p.8 Figure 3A; supplement p.2 Table S2 (n=132 for RPL and mean)",
 check_only="--check-only" %in% arguments)
cat(matrix_id,": 35 published pairs, 31 unreported; pair N=132-133.\n")
