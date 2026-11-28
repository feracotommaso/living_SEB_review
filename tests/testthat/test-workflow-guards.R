withr::local_dir(here::here())
source('workflow.R')
source('R/dedup_helpers.R')
suppressWarnings(suppressPackageStartupMessages(library(CiteSource)))

component_guard_fixture <- function() {
  root <- tempfile('component_guard_'); dir.create(root)
  batch <- '2026-11-external-01'; paths <- wf_screen_paths(batch)
  for (p in c(paths$ft, paths$input, 'data/matrix_codebook.csv', 'data/topics_codebook.csv',
      'config/coding/legacy_31_fields.csv', 'config/coding/variable_suffixes.csv',
      'config/coding/topic_aliases.csv', 'config/coding/matrix_exclusions.csv',
      'schemas/full_text_eligibility_decision.schema.json',
      'data/3.meta_data/matrices/0150a.xlsx')) {
    target <- file.path(root,p); dir.create(dirname(target),recursive=TRUE,showWarnings=FALSE)
    stopifnot(file.copy(p,target))
  }
  records <- wf_read(wf_records_path); records <- records[records$matrix_id=='0150a',,drop=FALSE]
  rownames(records) <- NULL
  dir.create(file.path(root,wf_coding_dir),recursive=TRUE,showWarnings=FALSE)
  readr::write_csv(records,file.path(root,wf_records_path),na='')
  for (name in c('sources.csv','evidence.csv')) {
    x <- wf_read(file.path(wf_coding_dir,name))
    readr::write_csv(x[FALSE,],file.path(root,wf_coding_dir,name),na='')
  }
  dir.create(file.path(root,'data/3.meta_data/basic_info'),recursive=TRUE,showWarnings=FALSE)
  writexl::write_xlsx(records[,coding_dictionary()$field,drop=FALSE],
    file.path(root,'data/3.meta_data/basic_info/fixture.xlsx'))
  list(root=root,batch=batch,paths=paths,records=records)
}

test_that('changed full-text components block preparation and direct integration before writes', {
  f <- component_guard_fixture(); withr::local_dir(f$root)
  wf_export_coding(force=TRUE)
  protected <- c(wf_records_path,wf_coding_path,'data/3.meta_data/matrices/0150a.xlsx')
  before <- tools::md5sum(protected)
  decision <- wf_read(f$paths$ft)
  decision$eligible_quantitative_components <- 'Synthetic replacement component'
  readr::write_csv(decision,f$paths$ft,na='')
  expect_error(wf_prepare_coding(f$batch),'Riconcilia i campioni')
  expect_error(wf_build_results(),'Riconcilia i campioni')
  expect_identical(tools::md5sum(protected),before)
  # An explicit reconciliation of the sample label permits the new decision.
  reconciled <- f$records
  reconciled$component_label <- decision$eligible_quantitative_components
  expect_equal(wf_build_results(reconciled)$metadata$matrix_id,'0150a')
})

test_that('unchanged eligibility and paper-level review/exclusion remain supported', {
  f <- component_guard_fixture(); withr::local_dir(f$root)
  expect_equal(wf_prepare_coding(f$batch),f$records)
  expect_equal(wf_build_results()$metadata$matrix_id,'0150a')
  decision <- wf_read(f$paths$ft)
  decision$eligible_quantitative_components <- NA_character_
  decision$final_route <- 'review'; decision$meta_status <- 'ineligible'
  decision$meta_exclusion_reason <- 'noNewData'
  readr::write_csv(decision,f$paths$ft,na='')
  expect_equal(wf_prepare_coding(f$batch)$final_decision,'review')
  expect_equal(nrow(wf_build_results()$metadata),0L)
  decision$final_route <- 'exclude'; decision$review_eligible <- 'FALSE'
  readr::write_csv(decision,f$paths$ft,na='')
  expect_equal(wf_prepare_coding(f$batch)$final_decision,'exclude')
  expect_equal(nrow(wf_build_results()$review),0L)
})

promotion_guard_fixture <- function() {
  root <- tempfile('promotion_guard_'); dir.create(root)
  unique <- tibble::tibble(duplicate_id=c('1','2','3'),record_ids=c('1','2','3'),
    author=c('Alpha','Beta','Gamma'),title=c('First','Second','Third'),year=rep('2026',3),
    journal=rep('Fixture journal',3),doi=rep('',3),abstract=rep('',3),
    cite_source=rep('Scopus',3),cite_label=rep('fixture',3),cite_string=rep('fixture',3))
  pairs <- data.frame(duplicate_id.x='1',duplicate_id.y='2')
  saveRDS(list(unique=unique,manual_dedup=pairs),file.path(root,'update_dedup_result.rds'))
  review <- pairs; review$result <- 'no_match'
  readr::write_csv(review,file.path(root,'human_duplicates.csv'),na='')
  list(root=root,unique=unique,pairs=pairs,review=review)
}

test_that('promotion rejects incomplete or changed reviews and accepts regenerated proposals', {
  f <- promotion_guard_fixture()
  expect_silent(validate_promotion_review(f$root,f$unique))
  f$review$result <- ''
  readr::write_csv(f$review,file.path(f$root,'human_duplicates.csv'),na='')
  expect_error(validate_promotion_review(f$root,f$unique),'Every candidate pair')
  f$review$result <- 'match'
  readr::write_csv(f$review,file.path(f$root,'human_duplicates.csv'),na='')
  expect_error(validate_promotion_review(f$root,f$unique),'rerun 04_update_finalize')
  updated <- CiteSource::dedup_citations_add_manual(f$unique,f$review)
  expect_equal(nrow(updated),2L)
  expect_silent(validate_promotion_review(f$root,updated[2:1,]))
  f$review$result <- 'no_match'
  readr::write_csv(f$review,file.path(f$root,'human_duplicates.csv'),na='')
  expect_error(validate_promotion_review(f$root,updated),'rerun 04_update_finalize')
  expect_silent(validate_promotion_review(f$root,f$unique))
  # A completed but different pair is not the review of this prepared batch.
  f$review$duplicate_id.y <- '3'
  readr::write_csv(f$review,file.path(f$root,'human_duplicates.csv'),na='')
  expect_error(validate_promotion_review(f$root,updated),'same candidate pairs')
})

test_that('promotion supports legacy Excel review and batches with no manual candidates', {
  f <- promotion_guard_fixture()
  unlink(file.path(f$root,'human_duplicates.csv'))
  writexl::write_xlsx(list(review=f$review),file.path(f$root,'update_candidate_pairs_review.xlsx'))
  expect_silent(validate_promotion_review(f$root,f$unique))
  f$review$result <- ''
  writexl::write_xlsx(list(review=f$review),file.path(f$root,'update_candidate_pairs_review.xlsx'))
  expect_error(validate_promotion_review(f$root,f$unique),'Every candidate pair')
  unlink(file.path(f$root,'update_candidate_pairs_review.xlsx'))
  saveRDS(list(unique=f$unique,manual_dedup=f$pairs[FALSE,]),file.path(f$root,'update_dedup_result.rds'))
  expect_silent(validate_promotion_review(f$root,f$unique))
  readr::write_csv(f$review,file.path(f$root,'human_duplicates.csv'),na='')
  expect_error(validate_promotion_review(f$root,f$unique),'same candidate pairs')
  unlink(file.path(f$root,'update_dedup_result.rds'))
  expect_error(validate_promotion_review(f$root,f$unique),'Missing deduplication result')
})

test_that('promotion wrapper rejects unsaved workbook edits before invoking the registry script', {
  f <- component_guard_fixture(); withr::local_dir(f$root)
  wf_export_screening(f$batch,force=TRUE)
  e <- new.env(parent=environment(promuovi_registro))
  e$wf_script <- function(...) TRUE
  promote <- promuovi_registro; environment(promote) <- e
  expect_true(promote(f$batch))
  wb <- openxlsx::loadWorkbook(f$paths$book)
  openxlsx::writeData(wb,'abstract','Synthetic unsaved review',startRow=2,
    startCol=match('human_rationale',names(wf_read_book(f$paths$book,'abstract'))),colNames=FALSE)
  openxlsx::saveWorkbook(wb,f$paths$book,overwrite=TRUE)
  expect_true(wf_book_has_edits(f$paths$book))
  expect_error(promuovi_registro(f$batch),'Importa prima')
})

test_that('the promotion script rechecks unresolved decisions before confirmation or registry writes', {
  f <- promotion_guard_fixture(); batch <- '2026-12'
  f$review$result <- ''; readr::write_csv(f$review,file.path(f$root,'human_duplicates.csv'),na='')
  readr::write_csv(f$unique,file.path(f$root,paste0('records_master_full_proposed_',batch,'.csv')))
  e <- new.env(parent=globalenv()); e$commandArgs <- function(...) character()
  e$interactive <- function() TRUE; e$readline <- function(...) stop('Confirmation must not be reached')
  e$source <- function(file,...) if(basename(file)!='dedup_config.R') base::sys.source(file,envir=e)
  e$batch_dir <- f$root; e$registry_dir <- f$root; e$batch_id <- batch
  e$registry_file <- file.path(f$root,'records_master_full.csv')
  e$require_rayyan_comparison <- FALSE; e$workflow_version <- 'fixture'
  writeLines('Original disposable registry',e$registry_file)
  before <- tools::md5sum(e$registry_file)
  expect_error(sys.source('scripts/dedup/06_promote_registry.R',e),'Every candidate pair')
  expect_identical(tools::md5sum(e$registry_file),before)
  expect_false(file.exists(file.path(f$root,paste0('records_master_full_through_',batch,'.csv'))))
})
