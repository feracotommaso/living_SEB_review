withr::local_dir(here::here())
source("app/R/utils.R")
source("app/R/variable_lookup.R")
source("app/R/variable_explorer.R")

test_that("coverage distinguishes exact variables, variants and standard-domain associations", {
  vars <- data.frame(column_name=c("selfmanagement", "teacher", "facet_with_underscore", "out", "outtask", "empty"))
  data <- data.frame(paper_id=c("0087", "0156", "0001"), matrix_id=c("0087a", "0156a", "0001a"), n=c(373,133,2),
    facet_with_underscore_teacher=c(.2,NA,NA), outtask_selfmanagement=c(NA,.3,NA), out_selfmanagement=c(NA,NA,.5))
  result <- variable_coverage(vars, data, "selfmanagement")
  expect_equal(result$articles[result$column_name=="teacher"], 1)
  expect_equal(result$domain_articles[result$column_name=="teacher"], 0)
  expect_equal(result$domain_articles[result$column_name=="outtask"], 1)
  expect_equal(result$domain_articles[result$column_name=="out"], 0)
  expect_equal(result$matrices[result$column_name=="empty"], 0)
  expect_identical(variable_pair_columns("underscore", vars$column_name, names(data)), character())
  coverage <- data.frame(k=rep(0,5))
  expect_match(meta_availability_message("teacher",data,vars$column_name,"selfmanagement",coverage), "0087")
  expect_match(meta_availability_message("empty",data,vars$column_name,"selfmanagement",coverage), "No quantitative matrix")
  expect_match(meta_availability_message("out",data[2,,drop=FALSE],vars$column_name,"selfmanagement",coverage,
    variants="outtask"), "Separate measurement variants")
})

test_that("the catalogue searches definitions, preserves grouping and exports exact codes", {
  data <- data.frame(Grouping=c("Cognition","Education"),Subgroup=c("Executive functions","Achievement"),
    Variable=c("General executive functioning composite","Academic achievement"),
    Definition=c("A composite of inhibitory control and working memory","Grades"),
    Code=c("efcomposite","academicachievement"),Synonyms=c("cognitive control","GPA"),Notes="",
    Measurement="See source article",Articles=c(1,2))
  expect_equal(variable_explorer_filter(data,"working memory")$Code,"efcomposite")
  expect_equal(variable_explorer_filter(data,"gpa")$Code,"academicachievement")
  expect_equal(nrow(variable_explorer_filter(data,"working memory",groups="Education")),0)
  expect_equal(nrow(variable_explorer_filter(data[FALSE,],"missing")),0)
  expect_match(as.character(variable_hierarchy_ui(data)),"<details")
  expect_match(as.character(variable_hierarchy_ui(data)),"efcomposite")
})

test_that("specific-topic OR and AND operate across complete article coding", {
  data <- data.frame(paper_id=c("0001","0002","0003"),author_et_al="A",year="2026",title="T",doi="",
    review_topics=c("a; b","a","b; c"),country=c("Italy; Germany","Italy","Spain"))
  topics <- data.frame(Topic=c("a","b","c"),Broad_topic=c("g1","g2","g2"))
  run <- function(...)makeReviewTable(data=data,topics_df=topics,...)$filteredData$paper_id
  expect_equal(run(subtopics=c("a","b"),topic_match="any"),data$paper_id)
  expect_equal(run(subtopics=c("a","b"),topic_match="all"),"0001")
  expect_equal(run(topics="g1",subtopics="b"),"0001")
  expect_equal(run(countries="Germany"),"0001")
  expect_equal(run(subtopics="b",countries="Italy"),"0001")
  expect_equal(run(subtopics="c",countries="Italy"),character())
})
