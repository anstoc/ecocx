test_that("Adding and removing Ecosampler to the factor set works", {
  xml_model=paste0(system.file('extdata', package = 'ecocx'),"/anchovy_bay_ecosim_ecosampler_ex.eiixml")
  #xml_model="C:\\Users\\ANC\\OneDrive - NIVA\\Projects\\2025\\2025CLIMAX\\WP1\\Test_psfj_model\\final_model_sustainability.eiixml"
  m=load_model_from_xml(xml_model)
  factor_set=new_ecosim_factor_set(m)
  factor_set=add_factor_ecosampler(factor_set,m)
  expect_equal(factor_set$others$ecosampler$samples,unique(m$ecosampler$groups$SampleID))
  factor_set=remove_factor_ecosampler(factor_set)
  expect_null(factor_set$others)
  v=c("1","11","25","36")
  factor_set=add_factor_ecosampler(factor_set,m,v)
  expect_equal(factor_set$others$ecosampler$samples,v)
})
