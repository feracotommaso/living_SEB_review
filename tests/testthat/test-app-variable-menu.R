withr::local_dir(here::here())
source('app/R/variable_lookup.R')

test_that('task self-appraisals do not create phantom global domain variants', {
  variables <- data.frame(column_name=c('socialengagement','task_socialengagement',
    'cooperation','task_cooperation','sex'),
    label=c('Social engagement','Task social engagement','Cooperation','Task cooperation','Sex'))
  suffixes <- data.frame(suffix=c('self','other'),label=c('Self-rated performance','Other-report'))
  for(pair in c('cooperation_task_socialengagementself','task_socialengagementself_cooperation')) {
    menu <- variable_menu_lookup(variables,pair,suffixes)
    expect_true('task_socialengagementself' %in% menu$column_name)
    expect_false('socialengagementself' %in% menu$column_name)
    expect_identical(menu$base_name[menu$column_name=='task_socialengagementself'],'task_socialengagement')
  }
  menu <- variable_menu_lookup(variables,c('socialengagementother_sex',
    'task_cooperationself_task_socialengagementself'),suffixes)
  expect_true(all(c('socialengagementother','task_cooperationself','task_socialengagementself') %in% menu$column_name))
  expect_false(any(c('cooperationself','socialengagementself','task_cooperationother') %in% menu$column_name))
})
