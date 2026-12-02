withr::local_dir(here::here())
source('app/R/utils.R')
source('app/R/meta_analysis.R')
source('app/R/masem_workflow.R')

expect_brief <- function(x) {
  expect_lte(brief_words(x$text), 100L)
  expect_lte(length(x$sentences), 4L)
  if(is.null(x$bullets)) expect_identical(x$text, paste(x$sentences, collapse=' '))
  else expect_true(all(vapply(x$bullets,function(b) grepl(paste0('- ',b),x$text,fixed=TRUE),logical(1))))
  expect_false(grepl('non-causal|uncertain intervals|no association|good fit|beta|β', x$text, ignore.case=TRUE))
}

brief_meta_fixture <- function() {
  list(metaRes=data.frame(skill=letters[1:5], k=c(2,5,5,5,5),
    r=c(.2,-.2,0,.2,.2),rcil=c(.1,-.3,-.1,.00001,.1),rciu=c(.3,-.1,.1,.3,.3),
    rpil=-.2,rpiu=.4,status='Estimated'),
    used_data=data.frame(paper_id=c('1','1','2'),matrix_id=c('1','2','3')),
    labels=setNames(c(letters[1:5],'Achievement'),c(letters[1:5],'y')),
    selection=list(outcome='y'))
}

brief_sem_fixture <- function(syntax='y ~ x', estimates=.2, se=.05) {
  parsed <- lavaan::lavParseModelString(syntax,as.data.frame=TRUE)
  paths <- parsed[parsed$op %in% c('~','=~','~~') & parsed$lhs!=parsed$rhs,]
  variables <- unique(c(paths$lhs,paths$rhs))
  A <- matrix(0,length(variables),length(variables),dimnames=list(variables,variables))
  S <- diag(length(variables)); dimnames(S) <- dimnames(A)
  parameters <- data.frame(matrix=ifelse(paths$op=='~~','S0','A0'),
    row=ifelse(paths$op=='=~',paths$rhs,paths$lhs),
    col=ifelse(paths$op=='=~',paths$lhs,paths$rhs),
    Estimate=rep(estimates,length.out=nrow(paths)),check.names=FALSE)
  parameters[['Std.Error']] <- rep(se,length.out=nrow(paths))
  for(i in seq_len(nrow(parameters))) {
    p <- parameters[i,]
    if(p$matrix=='A0') A[p$row,p$col] <- p$Estimate
    else S[p$row,p$col] <- S[p$col,p$row] <- p$Estimate
  }
  list(ok=TRUE,user_model=syntax,labels=setNames(variables,variables),RAM=list(A=A),
    model=list(mx.fit=list(Amatrix=list(result=A),Smatrix=list(result=S))),
    summary=list(parameters=parameters,ChiDoF=0,CFI=1,RMSEA=0),
    diagnostics='Optimizer status: 0',
    data=list(basic_info=data.frame(paper_id=c('1','1','2')),pairs=data.frame(k=5)))
}

test_that('correlation summaries use unrounded intervals and handle sparse or failed skills', {
  run <- brief_meta_fixture()
  text <- meta_brief(run)
  expect_brief(text)
  expect_match(text$text,'d: positive',fixed=TRUE)
  expect_match(text$text,'Few contributing matrices',fixed=TRUE)
  expect_length(text$bullets,5L)
  expect_match(text$bullets[3],'CI includes zero',fixed=TRUE)
  expect_identical(brief_direction(.00001,.1),'positive')
  expect_identical(brief_direction(-.1,0),'uncertain')
  expect_identical(brief_direction(NA,.1),'unavailable')
  run$metaRes$r[1] <- NA
  run$metaRes$status[2] <- 'Estimated with warning'
  text <- meta_brief(run)
  expect_brief(text)
  expect_match(text$text,'not estimable',fixed=TRUE)
  expect_match(text$text,'warnings',fixed=TRUE)
  run$metaRes$r[] <- NA
  expect_identical(meta_brief(run)$kind,'unavailable')
})

test_that('long labels and warnings compact all results without significance selection', {
  run <- brief_meta_fixture()
  run$labels[] <- 'A long label. With punctuation! And many words?'
  run$metaRes$status[] <- 'Estimated with warning'
  text <- meta_brief(run)
  expect_brief(text)
  expect_length(text$bullets,5L)
  expect_true(all(vapply(seq_len(5),function(i) startsWith(text$bullets[i],paste0(letters[i],':')) ||
    grepl(paste0('(',letters[i],')'),text$bullets[i],fixed=TRUE),logical(1))))
  expect_match(text$text,'warnings',fixed=TRUE)
})

test_that('MetaSEM distinguishes paths, loadings and covariances and respects saturation', {
  cases <- c('y ~ x','F =~ x + y','x ~~ y','F2 ~ F1\nF1 =~ x\nF2 =~ y')
  for(syntax in cases) {
    run <- brief_sem_fixture(syntax)
    focus <- masem_brief_scope(run)$outcomes[1]
    text <- masem_brief(run,focus)
    expect_brief(text)
    expect_match(text$text,'saturated',fixed=TRUE)
    expect_match(text$text,'fixed at zero',fixed=TRUE)
    if(syntax=='y ~ x') expect_match(text$text,'conditional association',fixed=TRUE)
    if(syntax=='F =~ x + y') expect_match(text$text,'loading',fixed=TRUE)
    if(syntax=='x ~~ y') expect_match(text$text,'covariance',fixed=TRUE)
    if(grepl('F2 ~',syntax,fixed=TRUE)) {
      expect_match(text$text,'conditional association',fixed=TRUE)
      expect_match(text$text,'loading',fixed=TRUE)
    }
  }
  run <- brief_sem_fixture('y ~ 0.5*x')
  run$summary$parameters <- run$summary$parameters[FALSE,]
  expect_match(masem_brief(run)$text,'No free path estimates',fixed=TRUE)
})

test_that('complex models offer overall and outcome summaries of every selected path', {
  run <- brief_sem_fixture('y ~ a + b + c + d\nz ~ a',c(.2,-.2,0,.3,.2))
  overall <- masem_brief(run)
  expect_brief(overall)
  expect_true(overall$complex)
  expect_match(overall$text,'Select an outcome',fixed=TRUE)
  focused <- masem_brief(run,'y')
  expect_brief(focused)
  expect_identical(focused$focus,'y')
  expect_identical(focused$bullets,c('Positive: 2 (a; d)','Negative: 1 (b)','CI includes zero: 1 (c)'))
  expect_match(masem_brief(run,'z')$text,'Positive: 1 (a)',fixed=TRUE)
  expect_identical(masem_brief(run,'missing')$text,overall$text)
  run$labels[] <- 'A long outcome. With several extra words!'
  expect_brief(masem_brief(run,'y'))
})

test_that('large path sets preserve all direction counts and disclose shortened names', {
  syntax <- paste('y ~',paste(paste0('x',seq_len(150)),collapse=' + '))
  run <- brief_sem_fixture(syntax,rep(c(.2,-.2,0),50))
  run$labels[] <- 'A long label with many words and punctuation.'
  run$data$pairs$k[] <- 2
  run$diagnostics <- c(run$diagnostics,'A model warning')
  text <- masem_brief(run,'y')
  expect_brief(text)
  expect_length(text$bullets,3)
  expect_match(text$bullets[1],'Positive: 50 (x1; x4; x7; +47 more)',fixed=TRUE)
  expect_match(text$bullets[2],'Negative: 50 (x2; x5; x8; +47 more)',fixed=TRUE)
  expect_match(text$bullets[3],'CI includes zero: 50 (x3; x6; x9; +47 more)',fixed=TRUE)
  expect_match(text$text,'sparse',fixed=TRUE)
  expect_match(text$text,'warnings',fixed=TRUE)
  meta <- brief_meta_fixture()
  meta$labels[] <- 'A long label with many words.'
  meta$metaRes$rcil[] <- -.1; meta$metaRes$rciu[] <- .1
  meta$metaRes$status[] <- 'Estimated with warning'
  text <- meta_brief(meta)
  expect_brief(text)
  expect_length(text$bullets,5)
  expect_true(all(grepl('CI includes zero',text$bullets,fixed=TRUE)))
})

test_that('inadmissible and unvalidated SEM solutions do not get ordinary interpretations', {
  run <- brief_sem_fixture()
  run$ok <- FALSE
  expect_identical(masem_brief(run)$kind,'unavailable')
  run$ok <- TRUE
  run$model$mx.fit$Smatrix$result[1,1] <- -.1
  expect_identical(masem_brief(run)$kind,'inadmissible')
  run$model$mx.fit$Smatrix$result[,] <- NA_real_
  expect_identical(masem_brief(run)$kind,'inadmissible')
  run <- brief_sem_fixture('y ~ x\ny ~~ x',c(.5,-.4))
  text <- masem_brief(run)
  expect_brief(text)
  expect_false(grepl('R² =',text$text,fixed=TRUE))
})

test_that('HTML reports render the exact chosen paragraph with escaped labels', {
  text <- masem_brief(brief_sem_fixture('y ~ a + b + c + d'),'y')
  html <- paste(capture.output(report_brief(text)),collapse='\n')
  doc <- xml2::read_html(html)
  expect_identical(trimws(xml2::xml_text(xml2::xml_find_all(doc,'//li'))),text$bullets)
  expect_equal(length(xml2::xml_find_all(doc,'//p')),2L)
  escaped <- brief_result('A < B & C.')
  expect_match(paste(capture.output(report_brief(escaped)),collapse=''), 'A &lt; B &amp; C.',fixed=TRUE)
  for(template in c('app/report_meta.Rmd','app/report_masem.Rmd'))
    expect_match(paste(readLines(template,warn=FALSE),collapse='\n'),'else run$brief',fixed=TRUE)
})

test_that('both summary panels start expanded with native disclosure controls', {
  for(id in c('copy_meta_brief','copy_sem_brief')) {
    panel <- xml2::read_html(as.character(brief_panel(brief_result('Saved results.'),id)))
    expect_length(xml2::xml_find_all(panel,'//details[@open]'),1L)
    expect_identical(xml2::xml_text(xml2::xml_find_first(panel,'//details/summary')),'Results in brief')
    expect_identical(xml2::xml_text(xml2::xml_find_first(panel,'//div[@class="brief-content"]/p')),'Saved results.')
    expect_length(xml2::xml_find_all(panel,paste0('//details//button[@id="',id,'"]')),1L)
  }
})

test_that('complex outcome selection updates only current summaries, without refitting', {
  suppressPackageStartupMessages({library(shiny); library(shinyjs); library(tidyverse)})
  app <- new.env()
  app$combined_data <- readxl::read_excel('data/3.meta_data/meta_data/metadata.xlsx')
  app$admcol <- app$varlist <- read.csv('data/matrix_codebook.csv',colClasses='character')
  app$labels_app <- setNames(app$admcol$label,app$admcol$column_name)
  app$review <- read.csv('data/3.meta_data/review_data/review_data.csv',colClasses='character')
  app$topics_list <- read.csv('data/topics_codebook.csv',colClasses='character')
  for(file in c('utils.R','masem_workflow.R','review_browser.R','review_coding.R','meta_analysis.R'))
    sys.source(file.path('app/R',file),app)
  sys.source('app/server.R',app)
  counter <- new.env(); counter$fits <- 0L
  syntax <- 'academicachievement ~ selfmanagement + socialengagement + conscientiousness + extraversion'
  # Estimation has its own numerical regression tests; this isolates UI reactivity.
  app$masem_fit <- function(data,user_model,auto_covariances,labels) {
    counter$fits <- counter$fits+1L
    run <- brief_sem_fixture(user_model)
    run$data <- data; run$labels <- labels
    run
  }
  testServer(app$server, {
    session$setInputs(SEBdomains=c('selfmanagement','socialengagement'),
      PersonalityTraits=c('conscientiousness','extraversion'),Outcomes='academicachievement',
      auto_saturate=TRUE,lavmodel=syntax,k_info=1,fitSEM=1)
    expect_match(output$sem_brief_focus_ui$html,'Outcome or factor to summarize',fixed=TRUE)
    expect_match(sem_brief_current()$text,'Select an outcome',fixed=TRUE)
    session$setInputs(sem_brief_outcome='academicachievement')
    expect_identical(sem_brief_current()$focus,'academicachievement')
    expect_match(sem_brief_current()$text,'Positive: 4 (Self-management; Social engagement; BF Conscientiousness; BF Extraversion)',fixed=TRUE)
    expect_identical(counter$fits,1L)
    session$setInputs(sem_brief_outcome='')
    expect_match(sem_brief_current()$text,'Select an outcome',fixed=TRUE)
    expect_identical(counter$fits,1L)
    session$setInputs(lavmodel='academicachievement ~ selfmanagement')
    expect_error(sem_brief_current(),class='shiny.silent.error')
    expect_error(output$sem_brief_focus_ui,class='shiny.silent.error')
    expect_identical(counter$fits,1L)
  })
})
