withr::local_dir(here::here())
source("workflow.R")
source("R/extraction_helpers.R")

test_that("unknown pair N is allowed only for an unreported correlation", {
  expect_silent(wf_validate_pair_ns(c(133,132,NA_real_),c(.2,.3,NA_real_),133))
  expect_error(wf_validate_pair_ns(c(133,NA_real_),c(.2,.3),133),"incompatibile")
  expect_error(wf_validate_pair_ns(c(134,NA_real_),c(.2,NA_real_),133),"incompatibile")
  expect_error(wf_validate_pair_ns(c(1,NA_real_),c(.2,NA_real_),133),"incompatibile")
  expect_error(wf_validate_pair_ns(c(132.5,NA_real_),c(.2,NA_real_),133),"incompatibile")
})

test_that("published fallback preserves missing cells and creates no individuals", {
  m<-matrix(c(1,.2,NA,.2,1,.3,NA,.3,1),3,3,
    dimnames=list(c("selfmanagement","cooperation","innovation"),c("selfmanagement","cooperation","innovation")))
  pn<-matrix(133,3,3,dimnames=dimnames(m));pn[1,3]<-pn[3,1]<-NA_real_
  root<-tempfile("published_");dir.create(root)
  for(p in c("data/matrix_codebook.csv","config/coding/variable_suffixes.csv","data/3.meta_data/extraction/summary.csv")) {
    dest<-file.path(root,p);dir.create(dirname(dest),recursive=TRUE,showWarnings=FALSE);stopifnot(file.copy(p,dest))
  }
  withr::local_dir(root)
  extraction_export_published("9999","9999a",m,pn,133,"Synthetic published fixture")
  out<-wf_read("data/3.meta_data/matrices/9999a.csv")
  expect_true(is.na(out$innovation[1]))
  expect_true(is.na(wf_read("data/3.meta_data/pair_n/9999a.csv")$n[2]))
  expect_false(dir.exists("data/3.meta_data/open_data/individual_data"))
  expect_error(extraction_export_published("9999","9999a",m,replace(pn,is.na(pn),134),133,"fixture"),"incompatibile")
})
